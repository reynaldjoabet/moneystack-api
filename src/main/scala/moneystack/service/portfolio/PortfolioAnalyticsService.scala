package moneystack.service.portfolio

import java.time.LocalDate

import scala.collection.immutable.SortedSet

import zio.*

import moneystack.model.{Period, Title}
import moneystack.model.error.PortfolioError
import moneystack.model.money.{Bps, CurrencyCode, FxTable}
import moneystack.model.portfolio.*
import moneystack.repository.portfolio.{
  ActivityRepository,
  InvestmentAccountRepository,
  MarketRepository,
  PortfolioPlanRepository
}
import resourceserver.model.jose.Subject
import PortfolioChecks.*

/**
  * Portfolio read models (holdings, daily value history, performance, income, realized gains,
  * account values), allocation/targets/rebalancing, and contribution limits.
  */
private[portfolio] final class PortfolioAnalyticsService(
    accountRepository: InvestmentAccountRepository,
    market: MarketRepository,
    portfolioPlanRepository: PortfolioPlanRepository,
    activityRepository: ActivityRepository,
    chosenAccounts: (
        Subject,
        Option[List[InvestmentAccountId]]
    ) => IO[PortfolioError, List[InvestmentAccount]],
    loadScope: (
        Subject,
        Option[List[InvestmentAccountId]],
        CurrencyCode,
        ValuedDays,
        List[CurrencyCode]
    ) => IO[PortfolioError, (ValuationScope, ReplayContext)],
    books: (ValuationScope, ReplayContext, LocalDate) => IO[PortfolioError, List[Book]]
) {

  private def checkPeriod(from: LocalDate, to: LocalDate): IO[PortfolioError, Unit] =
    check(!from.isAfter(to), PortfolioError.InvalidPeriod(from, to))

  def holdings(
      owner: Subject,
      accounts: Option[List[InvestmentAccountId]],
      asOf: LocalDate,
      base: CurrencyCode
  ): IO[PortfolioError, Holdings] =
    for {
      (valuationScope, replayContext) <-
        loadScope(owner, accounts, base, ValuedDays.On(SortedSet(asOf)), Nil)
      accountBooks <- books(valuationScope, replayContext, asOf)
      positions    <- fromEither(Valuation.holdings(accountBooks, replayContext, asOf))
      total        <-
        fromEither(Valuation.totalOn(valuationScope, accountBooks, replayContext, asOf))
    } yield {
      val invested = positions.map(_.marketValueBase).sum
      Holdings(
        asOf,
        base,
        positions,
        money(total - invested),
        money(invested),
        money(total),
        money(positions.map(_.costBase).sum),
        money(positions.map(_.unrealizedBase).sum)
      )
    }

  def history(
      owner: Subject,
      accounts: Option[List[InvestmentAccountId]],
      from: LocalDate,
      to: LocalDate,
      base: CurrencyCode
  ): IO[PortfolioError, List[DailyValue]] =
    for {
      _                               <- checkPeriod(from, to)
      (valuationScope, replayContext) <-
        loadScope(owner, accounts, base, ValuedDays.EachOf(Period(from, to)), Nil)
      series <-
        PortfolioChecks.fromEither(Valuation.dailyValues(valuationScope, replayContext, from, to))
    } yield series

  def totalsOn(
      owner: Subject,
      dates: SortedSet[LocalDate],
      base: CurrencyCode
  ): IO[PortfolioError, Map[LocalDate, BigDecimal]] =
    for {
      (valuationScope, replayContext) <- loadScope(owner, None, base, ValuedDays.On(dates), Nil)
      values                          <-
        PortfolioChecks.fromEither(Valuation.dailyValuesOn(valuationScope, replayContext, dates))
    } yield values.map(value => value.date -> value.total).toMap

  def performance(
      owner: Subject,
      accounts: Option[List[InvestmentAccountId]],
      from: LocalDate,
      to: LocalDate,
      base: CurrencyCode
  ): IO[PortfolioError, PerformanceReport] =
    history(owner, accounts, from, to, base).map(series =>
      PerformanceReport(base, Performance.measure(series), Performance.curve(series))
    )

  def income(
      owner: Subject,
      accounts: Option[List[InvestmentAccountId]],
      from: LocalDate,
      to: LocalDate,
      base: CurrencyCode
  ): IO[PortfolioError, IncomeSummary] =
    for {
      _                  <- checkPeriod(from, to)
      investmentAccounts <-
        chosenAccounts(owner, accounts).map(_.filter(_.tracking == Tracking.Activities))
      // Not the books, which need every trade since the first one
      activities <- activityRepository.incomeForAccounts(owner, investmentAccounts.map(_.id))
      fxTable    <- Period
                   .around(activities.map(_.date))
                   .fold(ZIO.succeed(FxTable.empty))(
                     market.fxRates(base, activities.map(_.currency), _)
                   )
      incomeEvents <- ZIO.foreach(activities)(activity =>
                        fromEither(ActivityReplay.incomeOf(activity, fxTable, base))
                      )
    } yield {
      val incomeEventsByAccount = incomeEvents.groupBy(_.accountId)
      Analytics.income(
        investmentAccounts.flatMap(account => incomeEventsByAccount.getOrElse(account.id, Nil)),
        from,
        to,
        to
      )
    }

  def realized(
      owner: Subject,
      accounts: Option[List[InvestmentAccountId]],
      from: LocalDate,
      to: LocalDate,
      base: CurrencyCode
  ): IO[PortfolioError, RealizedGains] =
    for {
      _                               <- checkPeriod(from, to)
      (valuationScope, replayContext) <- loadScope(owner, accounts, base, ValuedDays.Never, Nil)
      accountBooks                    <- books(valuationScope, replayContext, to)
    } yield {
      val disposals =
        accountBooks.flatMap(_.disposals).filter(d => !d.date.isBefore(from)).sortBy(_.date)
      RealizedGains(
        base,
        disposals,
        money(disposals.map(_.proceedsBase).sum),
        money(disposals.map(_.costBase).sum),
        money(disposals.map(_.realizedBase).sum)
      )
    }

  def accountValues(
      owner: Subject,
      asOf: LocalDate,
      base: CurrencyCode
  ): IO[PortfolioError, Map[InvestmentAccountId, BigDecimal]] =
    for {
      (valuationScope, replayContext) <-
        loadScope(owner, None, base, ValuedDays.On(SortedSet(asOf)), Nil)
      accountBooks <- books(valuationScope, replayContext, asOf)
      totals       <- ZIO.foreach(valuationScope.accounts)(investmentAccount =>
                  fromEither(
                    Valuation.totalOn(
                      valuationScope.copy(accounts = List(investmentAccount)),
                      accountBooks.filter(_.accountId == investmentAccount.id),
                      replayContext,
                      asOf
                    )
                  ).map(investmentAccount.id -> _)
                )
    } yield totals.toMap

  // ---- allocation ----

  private def slices(
      owner: Subject,
      taxonomy: String,
      asOf: LocalDate,
      base: CurrencyCode
  ): IO[PortfolioError, List[Slice]] =
    for {
      held            <- holdings(owner, None, asOf, base)
      classifications <- market.classifications(held.positions.map(_.assetId).distinct)
    } yield Analytics.allocation(held.positions, held.cash, taxonomy, classifications)

  def allocation(
      owner: Subject,
      taxonomy: String,
      asOf: LocalDate,
      base: CurrencyCode
  ): IO[PortfolioError, List[Slice]] =
    slices(owner, taxonomy, asOf, base)

  def setTargets(
      owner: Subject,
      taxonomy: Taxonomy,
      targets: List[(Title, Bps)]
  ): IO[PortfolioError, List[AllocationTarget]] =
    for {
      _ <- fromEither(
             Analytics.validateTargets(
               targets.map((category, weight) => (category: String) -> (weight.value: Int))
             )
           )
      allocationTargets <-
        ZIO.foreach(targets)((categoryTitle, weight) =>
          newId.map(id =>
            AllocationTarget(TargetId.assume(id), owner, taxonomy, categoryTitle, weight)
          )
        )
      _ <- portfolioPlanRepository.setTargets(owner, taxonomy, allocationTargets)
    } yield allocationTargets

  def drift(
      owner: Subject,
      taxonomy: Taxonomy,
      asOf: LocalDate,
      base: CurrencyCode
  ): IO[PortfolioError, List[CategoryDrift]] =
    (slices(owner, taxonomy.value, asOf, base) <&> portfolioPlanRepository.targets(owner, taxonomy))
      .map(Analytics.drift)

  def rebalance(
      owner: Subject,
      taxonomy: Taxonomy,
      newCash: BigDecimal,
      rebalanceMode: RebalanceMode,
      asOf: LocalDate,
      base: CurrencyCode
  ): IO[PortfolioError, List[RebalanceTrade]] =
    for {
      _             <- check(newCash >= 0, PortfolioError.InvalidInput("new cash must not be negative"))
      currentSlices <- slices(owner, taxonomy.value, asOf, base)
      targets       <- portfolioPlanRepository.targets(owner, taxonomy)
      _             <-
        check(
          targets.nonEmpty,
          PortfolioError.InvalidTargets(s"no targets set for ${taxonomy.value}")
        )
    } yield Analytics.rebalance(currentSlices, targets, newCash, rebalanceMode)

  // ---- contribution limits ----

  def createLimit(
      owner: Subject,
      newContributionLimit: NewContributionLimit
  ): IO[PortfolioError, ContributionLimit] =
    for {
      _ <- check(
             newContributionLimit.year >= 1900 && newContributionLimit.year <= 2200,
             PortfolioError.InvalidInput("the year must be from 1900 to 2200")
           )
      _ <- check(
             isPositiveAmount(newContributionLimit.limitAmount),
             PortfolioError.InvalidInput("the limit must be positive")
           )
      _ <- check(
             newContributionLimit.accountIds.nonEmpty,
             PortfolioError.InvalidInput("a limit needs at least one account")
           )
      allInvestmentAccounts <- accountRepository.list(owner)
      _                     <- ZIO.foreachDiscard(newContributionLimit.accountIds.distinct)(id =>
             found(allInvestmentAccounts.find(_.id == id), PortfolioError.AccountNotFound(id))
           )
      id                       <- newId
      createdContributionLimit <- portfolioPlanRepository.createLimit(
                                    ContributionLimit(
                                      LimitId.assume(id),
                                      owner,
                                      newContributionLimit.name,
                                      newContributionLimit.year,
                                      newContributionLimit.limitAmount,
                                      newContributionLimit.currency,
                                      newContributionLimit.accountIds.distinct,
                                      newContributionLimit.startDate,
                                      newContributionLimit.endDate
                                    )
                                  )
    } yield createdContributionLimit

  def deleteLimit(owner: Subject, limitId: LimitId): IO[PortfolioError, Unit] =
    portfolioPlanRepository
      .deleteLimit(owner, limitId)
      .flatMap(deleted => check(deleted, PortfolioError.LimitNotFound(limitId)))

  def limits(owner: Subject, base: CurrencyCode): IO[PortfolioError, List[LimitProgress]] =
    for {
      contributionLimits              <- portfolioPlanRepository.limits(owner)
      (valuationScope, replayContext) <-
        loadScope(owner, None, base, ValuedDays.Never, contributionLimits.map(_.currency))
      accountBooks    <- books(valuationScope, replayContext, LocalDate.MAX)
      limitProgresses <-
        ZIO.foreach(contributionLimits)(contributionLimit =>
          fromEither(
            Analytics.limitProgress(contributionLimit, accountBooks, replayContext.fx, base)
          )
        )
    } yield limitProgresses

}
