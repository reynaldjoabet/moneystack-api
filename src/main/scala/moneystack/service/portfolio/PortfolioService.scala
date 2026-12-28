package moneystack.service.portfolio

import java.time.{Instant, LocalDate}

import scala.collection.immutable.SortedSet

import zio.{Scope as _, *}

import moneystack.model.money.{Bps, CurrencyCode, FxTable}
import moneystack.model.portfolio.*
import moneystack.model.text.Title
import moneystack.repository.portfolio.{
  ActivityRepository,
  InvestmentAccountRepository,
  MarketRepository,
  PlanRepository
}
import resourceserver.model.jose.Subject
import com.augustnagro.magnum.DbTx
import PortfolioChecks.*

/**
  * Investment tracking: accounts, the instrument catalogue and market data, activities (validated
  * by replaying the account), CSV import, and the read models: holdings, value history,
  * performance, income, realised gains, allocation, rebalancing and contribution limits. Every read
  * is scoped to the owner and expressed in a base currency of the caller's choice.
  */
final class PortfolioService(
    accountsRepo: InvestmentAccountRepository,
    market: MarketRepository,
    activityRepo: ActivityRepository,
    plans: PlanRepository
) {

  import PortfolioService.*

  // ---- accounts ----

  def accounts(owner: Subject): UIO[List[InvestmentAccount]] = accountsRepo.list(owner)

  def createAccount(owner: Subject, newAccount: NewAccount): UIO[InvestmentAccount] =
    for {
      id                       <- uuid
      now                      <- Clock.instant
      createdInvestmentAccount <- accountsRepo.create(
                                    InvestmentAccount(
                                      InvestmentAccountId.assume(id),
                                      owner,
                                      newAccount.name,
                                      newAccount.kind,
                                      newAccount.tracking.getOrElse(Tracking.Activities),
                                      newAccount.currency,
                                      newAccount.group,
                                      active = true,
                                      now
                                    )
                                  )
    } yield createdInvestmentAccount

  def setAccountActive(
      owner: Subject,
      investmentAccountId: InvestmentAccountId,
      active: Boolean
  ): UIO[Option[InvestmentAccount]] =
    accountsRepo.setActive(owner, investmentAccountId, active)

  def recordBalance(
      owner: Subject,
      balanceSnapshot: BalanceSnapshot
  ): IO[PortfolioError, BalanceSnapshot] =
    for {
      investmentAccount <- owned(owner, balanceSnapshot.accountId)
      _                 <- check(
             investmentAccount.tracking == Tracking.Balances,
             PortfolioError.WrongTracking(investmentAccount.id, "balances")
           )
      _ <- accountsRepo.upsertSnapshot(balanceSnapshot)
    } yield balanceSnapshot

  private def owned(
      owner: Subject,
      investmentAccountId: InvestmentAccountId
  ): IO[PortfolioError, InvestmentAccount] =
    accountsRepo
      .list(owner)
      .flatMap(all =>
        found(
          all.find(_.id == investmentAccountId),
          PortfolioError.AccountNotFound(investmentAccountId)
        )
      )

  // ---- market data ----

  /**
    * What all users share and what `owner` added, by symbol: `limit` of those after `afterSymbol`.
    */
  def assets(owner: Subject, afterSymbol: Option[Symbol], limit: Int): UIO[List[Asset]] =
    market.assets(owner, afterSymbol, limit)

  // ---- watchlist ----

  /**
    * The assets `owner` follows, with their latest price up to `today`.
    */
  def watchlist(owner: Subject, today: LocalDate): UIO[List[WatchedAsset]] =
    for {
      followed <- market.watchlist(owner)
      quotes   <- market.recentQuotes(followed.map(_._1.id), today, 2)
    } yield followed.map((a, since) => watched(a, since, quotes))

  def watch(owner: Subject, assetId: AssetId): IO[PortfolioError, Unit] =
    Clock.instant
      .flatMap(market.watch(owner, assetId, _))
      .flatMap(ok => check(ok, PortfolioError.AssetNotFound(assetId)))

  def unwatch(owner: Subject, assetId: AssetId): IO[PortfolioError, Unit] =
    market.unwatch(owner, assetId).flatMap(ok => check(ok, PortfolioError.AssetNotFound(assetId)))

  /**
    * Adds an asset that only `owner` sees and uses.
    */
  def createOwnAsset(owner: Subject, requestedAsset: NewAsset): IO[PortfolioError, Asset] =
    newAsset(requestedAsset, shared = false).tap(market.createOwn(owner, _))

  /**
    * Adds an asset for all users. Whoever has one of their own with this symbol keeps it.
    */
  def createSharedAsset(requestedAsset: NewAsset): IO[PortfolioError, Asset] =
    newAsset(requestedAsset, shared = true).tap(asset =>
      market.createShared(asset).flatMap(check(_, PortfolioError.DuplicateSymbol(asset.symbol)))
    )

  private def newAsset(requestedAsset: NewAsset, shared: Boolean): UIO[Asset] =
    (uuid <*> Clock.instant).map((id, now) =>
      Asset(
        AssetId.assume(id),
        requestedAsset.symbol,
        requestedAsset.name,
        requestedAsset.kind,
        requestedAsset.currency,
        now,
        shared
      )
    )

  /**
    * Only for an asset that all users share.
    */
  def classifyShared(
      assetId: AssetId,
      taxonomy: Taxonomy,
      categories: List[(Title, Bps)]
  ): IO[PortfolioError, List[Classification]] =
    allShared(List(assetId)) *> classify(assetId, taxonomy, categories)

  def classifyOwn(
      owner: Subject,
      assetId: AssetId,
      taxonomy: Taxonomy,
      categories: List[(Title, Bps)]
  ): IO[PortfolioError, List[Classification]] =
    ownAsset(owner, assetId) *> classify(assetId, taxonomy, categories)

  private def allShared(assetIds: List[AssetId]): IO[PortfolioError, Unit] =
    market
      .sharedAmong(assetIds.distinct)
      .flatMap(sharedAssetIds =>
        ZIO.foreachDiscard(assetIds.find(!sharedAssetIds(_)))(id =>
          ZIO.fail(PortfolioError.AssetNotFound(id))
        )
      )

  private def ownAsset(owner: Subject, assetId: AssetId): IO[PortfolioError, Unit] =
    market.isOwn(owner, assetId).flatMap(check(_, PortfolioError.AssetNotFound(assetId)))

  private def classify(
      assetId: AssetId,
      taxonomy: Taxonomy,
      categories: List[(Title, Bps)]
  ): IO[PortfolioError, List[Classification]] =
    for {
      _ <- check(
             categories.map(_._2.value).sum <= 10_000 && !categories.exists(_._2.value == 0),
             PortfolioError.InvalidTargets(
               "category weights must be positive and total at most 10000 bps"
             )
           )
      _ <- check(
             categories.map(_._1).distinct.size == categories.size,
             PortfolioError.InvalidTargets("each category may appear once")
           )
      classifications =
        categories.map((category, weight) => Classification(assetId, taxonomy, category, weight))
      _ <- market.classify(assetId, taxonomy, classifications)
    } yield classifications

  /**
    * Only for assets that all users share.
    */
  def addSharedQuotes(quotes: List[Quote]): IO[PortfolioError, Int] =
    allShared(quotes.map(_.assetId)) *> addQuotes(quotes)

  /**
    * The prices of an asset of their own: nobody else sets them.
    */
  def addOwnQuotes(
      owner: Subject,
      assetId: AssetId,
      prices: List[ClosePrice]
  ): IO[PortfolioError, Int] =
    ownAsset(owner, assetId) *> addQuotes(
      prices.map(price => Quote(assetId, price.date, price.close))
    )

  private def addQuotes(quotes: List[Quote]): IO[PortfolioError, Int] =
    for {
      _ <-
        check(
          !quotes.exists(_.close < 0),
          PortfolioError.InvalidInput("prices must not be negative")
        )
      _ <- market.upsertQuotes(quotes)
    } yield quotes.size

  def addFxRates(fxRates: List[FxRate]): IO[PortfolioError, Int] =
    check(
      !fxRates.exists(rate => rate.from == rate.to || rate.rate <= 0),
      PortfolioError.InvalidInput("rates need two different currencies and a positive rate")
    ) *> market.upsertFx(fxRates).as(fxRates.size)

  // ---- loading ----

  /**
    * The owner's accounts (optionally a subset), their data, and the pricing context in `base`.
    * `valuedOn` is the one date a caller values positions on, if it only needs one: its latest
    * prices are then enough. Only the assets and exchange rates that are used are loaded, however
    * many there are.
    *
    * @param alsoIn
    *   currencies to convert to and from `base`, besides those of the data
    */
  private def load(
      owner: Subject,
      subset: Option[List[InvestmentAccountId]],
      base: CurrencyCode,
      valuedOn: Option[LocalDate] = None,
      alsoIn: List[CurrencyCode] = Nil
  ): IO[PortfolioError, (Scope, Engine.Context)] =
    for {
      allInvestmentAccounts    <- accountsRepo.list(owner)
      chosenInvestmentAccounts <-
        subset.fold(ZIO.succeed(allInvestmentAccounts))(investmentAccountIds =>
          ZIO.foreach(investmentAccountIds)(id =>
            found(allInvestmentAccounts.find(_.id == id), PortfolioError.AccountNotFound(id))
          )
        )
      ids                      = chosenInvestmentAccounts.map(_.id)
      (activities, snapshots) <- activityRepo.forAccounts(ids) <&> accountsRepo.snapshots(ids)
      held                     = activities.flatMap(_.assetId).distinct
      prices                   = valuedOn
                 .filterNot(_ => activities.exists(Engine.needsQuoteHistory))
                 .fold(market.quotes(held))(market.latestQuotes(held, _))
      (assets, quotes) <- market.assetsById(owner, held) <&> prices
      currencies        =
        chosenInvestmentAccounts.map(_.currency) ++ activities.map(_.currency) ++ assets.map(
          _.currency
        ) ++ alsoIn
      fxRates <- market.fxRates(base, currencies)
    } yield (
      Scope(
        chosenInvestmentAccounts,
        activities.groupBy(_.accountId),
        snapshots.groupBy(_.accountId)
      ),
      Engine.Context(assets.map(a => a.id -> a).toMap, PriceTable(quotes), FxTable(fxRates), base)
    )

  private def books(
      scope: Scope,
      context: Engine.Context,
      asOf: LocalDate
  ): IO[PortfolioError, List[Book]] =
    ZIO.foreach(scope.accounts.filter(_.tracking == Tracking.Activities))(investmentAccount =>
      from(
        Engine.replay(
          investmentAccount.id,
          scope.activities.getOrElse(investmentAccount.id, Nil).filter(!_.date.isAfter(asOf)),
          context
        )
      )
    )

  // ---- activities ----

  def activities(
      owner: Subject,
      investmentAccountId: Option[InvestmentAccountId],
      from: LocalDate,
      to: LocalDate,
      limit: Int
  ): UIO[List[Activity]] =
    accountsRepo.list(owner).flatMap { allInvestmentAccounts =>
      val ids = investmentAccountId.fold(allInvestmentAccounts.map(_.id))(id =>
        allInvestmentAccounts.filter(_.id == id).map(_.id)
      )
      activityRepo.between(ids, from, to, limit)
    }

  private def build(
      owner: Subject,
      activityId: ActivityId,
      newActivity: NewActivity,
      createdAt: Instant
  ): IO[PortfolioError, Activity] =
    for {
      investmentAccount <- owned(owner, newActivity.accountId)
      _                 <- check(
             investmentAccount.tracking == Tracking.Activities,
             PortfolioError.WrongTracking(investmentAccount.id, "activities")
           )
      _ <-
        check(investmentAccount.active, PortfolioError.InvalidActivity("the account is inactive"))
      _     <- ZIO.foreachDiscard(newActivity.counterAccountId)(owned(owner, _))
      asset <- (newActivity.assetId, newActivity.symbol) match {
                 case (Some(a), _)         => ZIO.some(a)
                 case (None, Some(symbol)) =>
                   market
                     .assetsBySymbol(owner, List(symbol))
                     .flatMap(assets =>
                       found(
                         assets.headOption,
                         PortfolioError.InvalidActivity(s"unknown symbol $symbol")
                       )
                     )
                     .map(a => Some(a.id))
                 case (None, None) => ZIO.none
               }
    } yield Activity(
      activityId,
      newActivity.accountId,
      asset,
      newActivity.kind,
      newActivity.date,
      newActivity.quantity,
      newActivity.unitPrice,
      newActivity.amount,
      newActivity.fee.getOrElse(BigDecimal(0)),
      newActivity.currency,
      newActivity.external.getOrElse(false),
      newActivity.counterAccountId,
      newActivity.note,
      None,
      createdAt
    )

  /**
    * Writes a change of the account's activities, after replaying the account with `change`
    * applied, so an edit can't leave a later sale unbacked.
    *
    * @param createdAssets
    *   assets that `write` adds, so they aren't there yet
    */
  private def replayed[A](
      owner: Subject,
      investmentAccountId: InvestmentAccountId,
      change: List[Activity] => List[Activity],
      createdAssets: List[Asset] = Nil
  )(write: DbTx ?=> Either[PortfolioError, A]): IO[PortfolioError, A] =
    load(owner, Some(List(investmentAccountId)), CurrencyCode.USD).flatMap { (_, context) =>
      activityRepo.change(investmentAccountId) { currentActivities =>
        val changedActivities = change(currentActivities)
        // Read again: `change` can bring new ones, and so can a request at the same moment
        val usedAssets =
          MarketRepository.usable(owner, changedActivities.flatMap(_.assetId).distinct)
        val assets = (usedAssets ++ createdAssets).map(a => a.id -> a).toMap
        // Validation is about quantities, not values, so missing FX rates must not block it.
        Engine
          .replay(
            investmentAccountId,
            changedActivities,
            context.copy(assets = assets, fx = FxTable.unity)
          )
          .map(_ => ())
      }(write)
    }

  def addActivity(owner: Subject, newActivity: NewActivity): IO[PortfolioError, Activity] =
    for {
      id             <- uuid
      now            <- Clock.instant
      activity       <- build(owner, ActivityId.assume(id), newActivity, now)
      storedActivity <- replayed(owner, activity.accountId, _ :+ activity)(
                          Right(ActivityRepository.insert(activity))
                        )
    } yield storedActivity

  def updateActivity(
      owner: Subject,
      activityId: ActivityId,
      newActivity: NewActivity
  ): IO[PortfolioError, Activity] =
    for {
      existingActivity <- findActivity(owner, activityId)
      built            <- build(owner, activityId, newActivity, existingActivity.createdAt)
      updatedActivity   = built.copy(importKey = existingActivity.importKey)
      _                <- check(
             updatedActivity.accountId == existingActivity.accountId,
             PortfolioError.InvalidActivity("an activity can't move between accounts")
           )
      written <- replayed(
                   owner,
                   updatedActivity.accountId,
                   _.map(activity => if (activity.id == activityId) updatedActivity else activity)
                 )(
                   Right(ActivityRepository.replace(updatedActivity))
                 )
      storedActivity <- found(written, PortfolioError.ActivityNotFound(activityId))
    } yield storedActivity

  def deleteActivity(owner: Subject, activityId: ActivityId): IO[PortfolioError, Unit] =
    for {
      existingActivity <- findActivity(owner, activityId)
      _                <- replayed(owner, existingActivity.accountId, _.filterNot(_.id == activityId))(
             Right(ActivityRepository.delete(activityId, existingActivity.accountId))
           )
    } yield ()

  private def findActivity(owner: Subject, activityId: ActivityId): IO[PortfolioError, Activity] =
    accountsRepo
      .list(owner)
      .flatMap(accounts => activityRepo.find(activityId, accounts.map(_.id)))
      .flatMap(found(_, PortfolioError.ActivityNotFound(activityId)))

  def importCsv(
      owner: Subject,
      investmentAccountId: InvestmentAccountId,
      csv: String,
      dryRun: Boolean
  ): IO[PortfolioError, ImportReport] = {
    val parsed = CsvImport.parse(csv)
    for {
      investmentAccount <- owned(owner, investmentAccountId)
      _                 <- check(
             investmentAccount.tracking == Tracking.Activities,
             PortfolioError.WrongTracking(investmentAccount.id, "activities")
           )
      _             <- check(parsed.errors.isEmpty, PortfolioError.ImportFailed(parsed.errors))
      symbols        = parsed.rows.flatMap(row => row.symbol.map(_ -> row.currency)).distinctBy(_._1)
      knownAssets   <- market.assetsBySymbol(owner, symbols.map(_._1))
      missing        = symbols.filterNot((symbol, _) => knownAssets.exists(_.symbol == symbol))
      now           <- Clock.instant
      createdAssets <-
        ZIO.foreach(missing)((symbol, currency) =>
          uuid.map(id =>
            Asset(
              AssetId.assume(id),
              symbol,
              Title.assume(symbol),
              AssetKind.Other,
              currency,
              now,
              shared = false
            )
          )
        )
      catalogue   = knownAssets ++ createdAssets
      bySymbol    = catalogue.map(asset => (asset.symbol: String) -> asset.id).toMap
      activities <- ZIO.foreach(parsed.rows)(importRow =>
                      uuid.map(id =>
                        Activity(
                          ActivityId.assume(id),
                          investmentAccountId,
                          importRow.symbol.flatMap(symbol => bySymbol.get(symbol)),
                          importRow.kind,
                          importRow.date,
                          importRow.quantity,
                          importRow.unitPrice,
                          importRow.amount,
                          importRow.fee,
                          importRow.currency,
                          importRow.external,
                          None,
                          importRow.note,
                          Some(importRow.key(investmentAccountId)),
                          now
                        )
                      )
                    )
      existing       <- activityRepo.forAccounts(List(investmentAccountId)).map(_.map(_.importKey).toSet)
      freshActivities =
        activities.filterNot(activity => existing(activity.importKey)).distinctBy(_.importKey)
      _ <- ZIO.foreachDiscard(freshActivities)(activity =>
             from(Engine.validate(activity, catalogue.map(asset => asset.id -> asset).toMap))
           )
      inserted <-
        if (dryRun) ZIO.succeed(freshActivities)
        else
          // Another import may have added some of them since
          replayed(
            owner,
            investmentAccountId,
            currentActivities => {
              val known = currentActivities.map(_.importKey).toSet
              currentActivities ++ freshActivities.filterNot(activity => known(activity.importKey))
            },
            createdAssets
          )(
            // In one transaction: a file that is refused adds no assets either
            MarketRepository
              .addOwn(owner, createdAssets)
              .map(_ => ActivityRepository.insertImported(freshActivities))
          )
    } yield ImportReport(
      parsed.rows.size,
      inserted.size,
      parsed.rows.size - inserted.size,
      missing.map(_._1),
      Nil
    )
  }

  // ---- read models ----

  def holdings(
      owner: Subject,
      accounts: Option[List[InvestmentAccountId]],
      asOf: LocalDate,
      base: CurrencyCode
  ): IO[PortfolioError, Holdings] =
    for {
      (scope, context) <- load(owner, accounts, base, Some(asOf))
      accountBooks     <- books(scope, context, asOf)
      positions        <- from(Valuation.holdings(accountBooks, context, asOf))
      day              <- from(Valuation.series(scope, context, asOf, asOf))
    } yield {
      val invested = positions.map(_.marketValueBase).sum
      val total    = day.lastOption.fold(BigDecimal(0))(_.total)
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
      _                <- period(from, to)
      (scope, context) <- load(owner, accounts, base)
      series           <- PortfolioChecks.from(Valuation.series(scope, context, from, to))
    } yield series

  /**
    * The total value on each of `dates`, in base currency; without the dates before the first
    * activity if there is none at all.
    */
  def totalsOn(
      owner: Subject,
      dates: SortedSet[LocalDate],
      base: CurrencyCode
  ): IO[PortfolioError, Map[LocalDate, BigDecimal]] =
    for {
      (scope, context) <- load(owner, None, base)
      values           <- PortfolioChecks.from(Valuation.on(scope, context, dates))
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
      _                <- period(from, to)
      (scope, context) <- load(owner, accounts, base)
      accountBooks     <- books(scope, context, LocalDate.MAX)
    } yield Analytics.income(accountBooks.flatMap(_.income), from, to, to)

  def realized(
      owner: Subject,
      accounts: Option[List[InvestmentAccountId]],
      from: LocalDate,
      to: LocalDate,
      base: CurrencyCode
  ): IO[PortfolioError, RealizedReport] =
    for {
      _                <- period(from, to)
      (scope, context) <- load(owner, accounts, base)
      accountBooks     <- books(scope, context, to)
    } yield {
      val disposals =
        accountBooks.flatMap(_.disposals).filter(d => !d.date.isBefore(from)).sortBy(_.date)
      RealizedReport(
        base,
        disposals,
        money(disposals.map(_.proceedsBase).sum),
        money(disposals.map(_.costBase).sum),
        money(disposals.map(_.realizedBase).sum)
      )
    }

  /**
    * Each account's total value on `asOf`, in base currency.
    */
  def accountValues(
      owner: Subject,
      asOf: LocalDate,
      base: CurrencyCode
  ): IO[PortfolioError, Map[InvestmentAccountId, BigDecimal]] =
    load(owner, None, base, Some(asOf)).flatMap { (scope, context) =>
      ZIO
        .foreach(scope.accounts)(investmentAccount =>
          from(
            Valuation
              .series(
                Scope(List(investmentAccount), scope.activities, scope.snapshots),
                context,
                asOf,
                asOf
              )
          )
            .map(series => investmentAccount.id -> series.lastOption.fold(BigDecimal(0))(_.total))
        )
        .map(_.toMap)
    }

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
      _ <- from(
             Analytics.validateTargets(
               targets.map((category, weight) => (category: String) -> (weight.value: Int))
             )
           )
      allocationTargets <-
        ZIO.foreach(targets)((categoryTitle, weight) =>
          uuid.map(id =>
            AllocationTarget(TargetId.assume(id), owner, taxonomy, categoryTitle, weight)
          )
        )
      _ <- plans.setTargets(owner, taxonomy, allocationTargets)
    } yield allocationTargets

  def drift(
      owner: Subject,
      taxonomy: Taxonomy,
      asOf: LocalDate,
      base: CurrencyCode
  ): IO[PortfolioError, List[DriftRow]] =
    (slices(owner, taxonomy.value, asOf, base) <&> plans.targets(owner, taxonomy))
      .map(Analytics.drift)

  def rebalance(
      owner: Subject,
      taxonomy: Taxonomy,
      newCash: BigDecimal,
      rebalanceMode: RebalanceMode,
      asOf: LocalDate,
      base: CurrencyCode
  ): IO[PortfolioError, List[RebalanceRow]] =
    for {
      _             <- check(newCash >= 0, PortfolioError.InvalidInput("new cash must not be negative"))
      currentSlices <- slices(owner, taxonomy.value, asOf, base)
      targets       <- plans.targets(owner, taxonomy)
      _             <-
        check(
          targets.nonEmpty,
          PortfolioError.InvalidTargets(s"no targets set for ${taxonomy.value}")
        )
    } yield Analytics.rebalance(currentSlices, targets, newCash, rebalanceMode)

  // ---- contribution limits ----

  def createLimit(owner: Subject, newLimit: NewLimit): IO[PortfolioError, ContributionLimit] =
    for {
      _ <- check(
             newLimit.year >= 1900 && newLimit.year <= 2200,
             PortfolioError.InvalidInput("the year must be from 1900 to 2200")
           )
      _ <- check(
             isPositiveAmount(newLimit.limitAmount),
             PortfolioError.InvalidInput("the limit must be positive")
           )
      _ <- check(
             newLimit.accountIds.nonEmpty,
             PortfolioError.InvalidInput("a limit needs at least one account")
           )
      allInvestmentAccounts <- accountsRepo.list(owner)
      _                     <- ZIO.foreachDiscard(newLimit.accountIds.distinct)(id =>
             found(allInvestmentAccounts.find(_.id == id), PortfolioError.AccountNotFound(id))
           )
      id                       <- uuid
      createdContributionLimit <- plans.createLimit(
                                    ContributionLimit(
                                      LimitId.assume(id),
                                      owner,
                                      newLimit.name,
                                      newLimit.year,
                                      newLimit.limitAmount,
                                      newLimit.currency,
                                      newLimit.accountIds.distinct,
                                      newLimit.startDate,
                                      newLimit.endDate
                                    )
                                  )
    } yield createdContributionLimit

  def deleteLimit(owner: Subject, limitId: LimitId): IO[PortfolioError, Unit] =
    plans
      .deleteLimit(owner, limitId)
      .flatMap(deleted => check(deleted, PortfolioError.LimitNotFound(limitId)))

  def limits(owner: Subject, base: CurrencyCode): IO[PortfolioError, List[LimitProgress]] =
    for {
      contributionLimits <- plans.limits(owner)
      (scope, context)   <- load(owner, None, base, alsoIn = contributionLimits.map(_.currency))
      accountBooks       <- books(scope, context, LocalDate.MAX)
      limitProgresses    <-
        ZIO.foreach(contributionLimits)(contributionLimit =>
          from(Analytics.limitProgress(contributionLimit, accountBooks, context.fx, base))
        )
    } yield limitProgresses

  private def period(from: LocalDate, to: LocalDate): IO[PortfolioError, Unit] =
    check(!from.isAfter(to), PortfolioError.InvalidPeriod(from, to))

}

object PortfolioService {

  export moneystack.model.portfolio.PortfolioApi.*

  val layer: URLayer[
    InvestmentAccountRepository & MarketRepository & ActivityRepository & PlanRepository,
    PortfolioService
  ] = ZLayer.derive[PortfolioService]

}
