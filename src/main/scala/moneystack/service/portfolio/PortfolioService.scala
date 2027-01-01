package moneystack.service.portfolio

import java.time.{Instant, LocalDate}

import scala.collection.immutable.SortedSet

import zio.*

import moneystack.http.request.portfolio.{
  CreateAssetRequest,
  CreateInvestmentAccountRequest,
  CreateLimitRequest,
  SaveActivityRequest,
  SetPriceSourceRequest
}
import moneystack.http.response.portfolio.{
  ActivityImportReport,
  Holdings,
  PerformanceReport,
  RealizedReport,
  WatchedAsset
}
import moneystack.model.{Period, Title}
import moneystack.model.error.PortfolioError
import moneystack.model.money.{Bps, CurrencyCode, FxQuote, FxTable}
import moneystack.model.portfolio.*
import moneystack.repository.portfolio.{
  ActivityRepository,
  InvestmentAccountRepository,
  MarketRepository,
  PortfolioPlanRepository,
  PriceSourceRepository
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
    accountRepository: InvestmentAccountRepository,
    market: MarketRepository,
    activityRepository: ActivityRepository,
    portfolioPlanRepository: PortfolioPlanRepository,
    priceSources: PriceSourceRepository
) {

  private val marketService = PortfolioMarketService(market, priceSources)

  private val analyticsService =
    PortfolioAnalyticsService(accountRepository, market, portfolioPlanRepository, loadScope, books)

  // ---- accounts ----

  def accounts(owner: Subject): UIO[List[InvestmentAccount]] = accountRepository.list(owner)

  def createAccount(
      owner: Subject,
      createInvestmentAccountRequest: CreateInvestmentAccountRequest
  ): UIO[InvestmentAccount] =
    for {
      id                       <- newId
      now                      <- Clock.instant
      createdInvestmentAccount <-
        accountRepository.create(
          InvestmentAccount(
            InvestmentAccountId.assume(id),
            owner,
            createInvestmentAccountRequest.name,
            createInvestmentAccountRequest.kind,
            createInvestmentAccountRequest.tracking.getOrElse(Tracking.Activities),
            createInvestmentAccountRequest.currency,
            createInvestmentAccountRequest.group,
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
    accountRepository.setActive(owner, investmentAccountId, active)

  def recordBalance(
      owner: Subject,
      balanceSnapshot: BalanceSnapshot
  ): IO[PortfolioError, BalanceSnapshot] =
    for {
      investmentAccount <- ownedAccount(owner, balanceSnapshot.accountId)
      _                 <- check(
             investmentAccount.tracking == Tracking.Balances,
             PortfolioError.WrongTracking(investmentAccount.id, "balances")
           )
      _ <- accountRepository.upsertSnapshot(owner, balanceSnapshot)
    } yield balanceSnapshot

  private def ownedAccount(
      owner: Subject,
      investmentAccountId: InvestmentAccountId
  ): IO[PortfolioError, InvestmentAccount] =
    accountRepository
      .list(owner)
      .flatMap(all =>
        found(
          all.find(_.id == investmentAccountId),
          PortfolioError.AccountNotFound(investmentAccountId)
        )
      )

  // ---- market data, watchlist & price sources ----

  def assets(owner: Subject, afterSymbol: Option[Symbol], limit: Int): UIO[List[Asset]] =
    marketService.assets(owner, afterSymbol, limit)

  def watchlist(owner: Subject, today: LocalDate): UIO[List[WatchedAsset]] =
    marketService.watchlist(owner, today)

  def watch(owner: Subject, assetId: AssetId): IO[PortfolioError, Unit] =
    marketService.watch(owner, assetId)

  def unwatch(owner: Subject, assetId: AssetId): IO[PortfolioError, Unit] =
    marketService.unwatch(owner, assetId)

  def createOwnAsset(
      owner: Subject,
      createAssetRequest: CreateAssetRequest
  ): IO[PortfolioError, Asset] =
    marketService.createOwnAsset(owner, createAssetRequest)

  def createSharedAsset(createAssetRequest: CreateAssetRequest): IO[PortfolioError, Asset] =
    marketService.createSharedAsset(createAssetRequest)

  def classifyShared(
      assetId: AssetId,
      taxonomy: Taxonomy,
      categories: List[(Title, Bps)]
  ): IO[PortfolioError, List[Classification]] =
    marketService.classifyShared(assetId, taxonomy, categories)

  def classifyOwn(
      owner: Subject,
      assetId: AssetId,
      taxonomy: Taxonomy,
      categories: List[(Title, Bps)]
  ): IO[PortfolioError, List[Classification]] =
    marketService.classifyOwn(owner, assetId, taxonomy, categories)

  def addSharedQuotes(quotes: List[Quote]): IO[PortfolioError, Int] =
    marketService.addSharedQuotes(quotes)

  def addOwnQuotes(
      owner: Subject,
      assetId: AssetId,
      prices: List[ClosePrice]
  ): IO[PortfolioError, Int] =
    marketService.addOwnQuotes(owner, assetId, prices)

  def priceSource(user: Subject, assetId: AssetId): UIO[Option[PriceSource]] =
    marketService.priceSource(user, assetId)

  def setSharedPriceSource(
      assetId: AssetId,
      setPriceSourceRequest: SetPriceSourceRequest
  ): IO[PortfolioError, PriceSource] =
    marketService.setSharedPriceSource(assetId, setPriceSourceRequest)

  def setOwnPriceSource(
      owner: Subject,
      assetId: AssetId,
      setPriceSourceRequest: SetPriceSourceRequest
  ): IO[PortfolioError, PriceSource] =
    marketService.setOwnPriceSource(owner, assetId, setPriceSourceRequest)

  def deleteSharedPriceSource(assetId: AssetId): IO[PortfolioError, Unit] =
    marketService.deleteSharedPriceSource(assetId)

  def deleteOwnPriceSource(owner: Subject, assetId: AssetId): IO[PortfolioError, Unit] =
    marketService.deleteOwnPriceSource(owner, assetId)

  def addFxRates(fxQuotes: List[FxQuote]): IO[PortfolioError, Int] =
    marketService.addFxRates(fxQuotes)

  // ---- loading ----

  /**
    * The owner's accounts (optionally a subset), their data, and the pricing context in `base`.
    * Only the assets, prices and exchange rates that are used are loaded, however many there are.
    *
    * @param valuedDays
    *   the days a caller values positions on
    *
    * @param alsoIn
    *   currencies to convert to and from `base`, besides those of the data
    */
  private def loadScope(
      owner: Subject,
      subset: Option[List[InvestmentAccountId]],
      base: CurrencyCode,
      valuedDays: ValuedDays,
      alsoIn: List[CurrencyCode] = Nil
  ): IO[PortfolioError, (ValuationScope, ReplayContext)] =
    for {
      allInvestmentAccounts    <- accountRepository.list(owner)
      chosenInvestmentAccounts <-
        subset.fold(ZIO.succeed(allInvestmentAccounts))(investmentAccountIds =>
          ZIO.foreach(investmentAccountIds)(id =>
            found(allInvestmentAccounts.find(_.id == id), PortfolioError.AccountNotFound(id))
          )
        )
      ids                      = chosenInvestmentAccounts.map(_.id)
      (activities, snapshots) <-
        activityRepository.forAccounts(owner, ids) <&> accountRepository.snapshots(owner, ids)
      held         = activities.flatMap(_.assetId).distinct
      transferDays = activities
                       .filter(ActivityReplay.needsQuote)
                       .flatMap(activity => activity.assetId.map(_ -> activity.date))
      (assets, quotes) <- market.assetsById(owner, held) <&> quotes(held, valuedDays, transferDays)
      currencies        =
        chosenInvestmentAccounts.map(_.currency) ++ activities.map(_.currency) ++ assets.map(
          _.currency
        ) ++ alsoIn
      valued    = valuedDays.span.toList.flatMap(period => List(period.from, period.to))
      converted = valued ++ activities.map(_.date) ++ snapshots.map(_.date)
      fxTable  <- Period
                   .around(converted)
                   .fold(ZIO.succeed(FxTable.empty))(market.fxRates(base, currencies, _))
    } yield (
      ValuationScope(
        chosenInvestmentAccounts,
        activities.groupBy(_.accountId),
        snapshots.groupBy(_.accountId)
      ),
      ReplayContext(
        assets.map(a => a.id -> a).toMap,
        PriceTable(quotes),
        fxTable,
        base
      )
    )

  /**
    * The prices of `held` on `valuedDays`, and those of transfers on their own days. Only these:
    * one transfer of ten years ago must not load the prices of all years since.
    */
  private def quotes(
      held: List[AssetId],
      valuedDays: ValuedDays,
      transferDays: List[(AssetId, LocalDate)]
  ): UIO[List[Quote]] = {
    val (ofPeriod, assetDays) = valuedDays match {
      case ValuedDays.Never          => (ZIO.succeed(Nil), Nil)
      case ValuedDays.EachOf(period) => (market.quotes(held, period), Nil)
      case ValuedDays.On(dates)      =>
        (ZIO.succeed(Nil), held.flatMap(assetId => dates.toList.map(assetId -> _)))
    }
    ofPeriod.zipWith(market.quotesOn((assetDays ++ transferDays).distinct))(_ ++ _)
  }

  private def books(
      valuationScope: ValuationScope,
      replayContext: ReplayContext,
      asOf: LocalDate
  ): IO[PortfolioError, List[Book]] =
    ZIO.foreach(valuationScope.accounts.filter(_.tracking == Tracking.Activities))(
      investmentAccount =>
        fromEither(
          ActivityReplay.replay(
            investmentAccount.id,
            valuationScope.activities
              .getOrElse(investmentAccount.id, Nil)
              .filter(!_.date.isAfter(asOf)),
            replayContext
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
    accountRepository.list(owner).flatMap { allInvestmentAccounts =>
      val ids = investmentAccountId.fold(allInvestmentAccounts.map(_.id))(id =>
        allInvestmentAccounts.filter(_.id == id).map(_.id)
      )
      activityRepository.between(owner, ids, from, to, limit)
    }

  private def buildActivity(
      owner: Subject,
      activityId: ActivityId,
      saveActivityRequest: SaveActivityRequest,
      createdAt: Instant
  ): IO[PortfolioError, Activity] =
    for {
      investmentAccount <- ownedAccount(owner, saveActivityRequest.accountId)
      _                 <- check(
             investmentAccount.tracking == Tracking.Activities,
             PortfolioError.WrongTracking(investmentAccount.id, "activities")
           )
      _ <-
        check(investmentAccount.active, PortfolioError.InvalidActivity("the account is inactive"))
      _     <- ZIO.foreachDiscard(saveActivityRequest.counterAccountId)(ownedAccount(owner, _))
      asset <- (saveActivityRequest.assetId, saveActivityRequest.symbol) match {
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
      saveActivityRequest.accountId,
      asset,
      saveActivityRequest.kind,
      saveActivityRequest.date,
      saveActivityRequest.quantity,
      saveActivityRequest.unitPrice,
      saveActivityRequest.amount,
      saveActivityRequest.fee.getOrElse(BigDecimal(0)),
      saveActivityRequest.currency,
      saveActivityRequest.external.getOrElse(false),
      saveActivityRequest.counterAccountId,
      saveActivityRequest.note,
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
  private def changeActivities[A](
      owner: Subject,
      investmentAccountId: InvestmentAccountId,
      change: List[Activity] => List[Activity],
      createdAssets: List[Asset] = Nil
  )(write: DbTx ?=> Either[PortfolioError, A]): IO[PortfolioError, A] =
    loadScope(owner, Some(List(investmentAccountId)), CurrencyCode.USD, ValuedDays.Never).flatMap {
      (_, replayContext) =>
        activityRepository.change(owner, investmentAccountId) { currentActivities =>
          val changedActivities = change(currentActivities)
          // Read again: `change` can bring new ones, and so can a request at the same moment
          val usedAssets =
            MarketRepository.usableAssets(owner, changedActivities.flatMap(_.assetId).distinct)
          val assets = (usedAssets ++ createdAssets).map(a => a.id -> a).toMap
          // Validation is about quantities, not values, so missing FX rates must not block it.
          ActivityReplay
            .replay(
              investmentAccountId,
              changedActivities,
              replayContext.copy(assets = assets, fx = FxTable.unity)
            )
            .map(_ => ())
        }(write)
    }

  def addActivity(
      owner: Subject,
      saveActivityRequest: SaveActivityRequest
  ): IO[PortfolioError, Activity] =
    for {
      id             <- newId
      now            <- Clock.instant
      activity       <- buildActivity(owner, ActivityId.assume(id), saveActivityRequest, now)
      storedActivity <- changeActivities(owner, activity.accountId, _ :+ activity)(
                          Right(ActivityRepository.insert(activity))
                        )
    } yield storedActivity

  def updateActivity(
      owner: Subject,
      activityId: ActivityId,
      saveActivityRequest: SaveActivityRequest
  ): IO[PortfolioError, Activity] =
    for {
      existingActivity <- findActivity(owner, activityId)
      built            <- buildActivity(owner, activityId, saveActivityRequest, existingActivity.createdAt)
      updatedActivity   = built.copy(importKey = existingActivity.importKey)
      _                <- check(
             updatedActivity.accountId == existingActivity.accountId,
             PortfolioError.InvalidActivity("an activity can't move between accounts")
           )
      written <- changeActivities(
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
      _                <- changeActivities(owner, existingActivity.accountId, _.filterNot(_.id == activityId))(
             Right(ActivityRepository.delete(activityId, existingActivity.accountId))
           )
    } yield ()

  private def findActivity(owner: Subject, activityId: ActivityId): IO[PortfolioError, Activity] =
    accountRepository
      .list(owner)
      .flatMap(accounts => activityRepository.find(owner, activityId, accounts.map(_.id)))
      .flatMap(found(_, PortfolioError.ActivityNotFound(activityId)))

  def importCsv(
      owner: Subject,
      investmentAccountId: InvestmentAccountId,
      csv: String,
      dryRun: Boolean
  ): IO[PortfolioError, ActivityImportReport] = {
    val parsedActivityCsv = CsvImport.parse(csv)
    for {
      investmentAccount <- ownedAccount(owner, investmentAccountId)
      _                 <- check(
             investmentAccount.tracking == Tracking.Activities,
             PortfolioError.WrongTracking(investmentAccount.id, "activities")
           )
      _ <- check(
             parsedActivityCsv.errors.isEmpty,
             PortfolioError.ImportFailed(parsedActivityCsv.errors)
           )
      symbols =
        parsedActivityCsv.rows
          .flatMap(row => row.symbol.map(_ -> row.currency))
          .distinctBy((symbol, _) => symbol)
      knownAssets   <- market.assetsBySymbol(owner, symbols.map((symbol, _) => symbol))
      missing        = symbols.filterNot((symbol, _) => knownAssets.exists(_.symbol == symbol))
      now           <- Clock.instant
      createdAssets <-
        ZIO.foreach(missing)((symbol, currency) =>
          newId.map(id =>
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
      activities <- ZIO.foreach(parsedActivityCsv.rows)(activityCsvRow =>
                      newId.map(id =>
                        Activity(
                          ActivityId.assume(id),
                          investmentAccountId,
                          activityCsvRow.symbol.flatMap(symbol => bySymbol.get(symbol)),
                          activityCsvRow.kind,
                          activityCsvRow.date,
                          activityCsvRow.quantity,
                          activityCsvRow.unitPrice,
                          activityCsvRow.amount,
                          activityCsvRow.fee,
                          activityCsvRow.currency,
                          activityCsvRow.external,
                          None,
                          activityCsvRow.note,
                          Some(activityCsvRow.key(investmentAccountId)),
                          now
                        )
                      )
                    )
      existing <-
        activityRepository
          .forAccounts(owner, List(investmentAccountId))
          .map(_.map(_.importKey).toSet)
      freshActivities =
        activities.filterNot(activity => existing(activity.importKey)).distinctBy(_.importKey)
      _ <- ZIO.foreachDiscard(freshActivities)(activity =>
             fromEither(
               ActivityReplay.validate(activity, catalogue.map(asset => asset.id -> asset).toMap)
             )
           )
      inserted <-
        if (dryRun) ZIO.succeed(freshActivities)
        else
          // Another import may have added some of them since
          changeActivities(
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
    } yield ActivityImportReport(
      parsedActivityCsv.rows.size,
      inserted.size,
      parsedActivityCsv.rows.size - inserted.size,
      missing.map((symbol, _) => symbol),
      Nil
    )
  }

  // ---- read models, allocation & contribution limits ----

  def holdings(
      owner: Subject,
      accounts: Option[List[InvestmentAccountId]],
      asOf: LocalDate,
      base: CurrencyCode
  ): IO[PortfolioError, Holdings] =
    analyticsService.holdings(owner, accounts, asOf, base)

  def history(
      owner: Subject,
      accounts: Option[List[InvestmentAccountId]],
      from: LocalDate,
      to: LocalDate,
      base: CurrencyCode
  ): IO[PortfolioError, List[DailyValue]] =
    analyticsService.history(owner, accounts, from, to, base)

  def totalsOn(
      owner: Subject,
      dates: SortedSet[LocalDate],
      base: CurrencyCode
  ): IO[PortfolioError, Map[LocalDate, BigDecimal]] =
    analyticsService.totalsOn(owner, dates, base)

  def performance(
      owner: Subject,
      accounts: Option[List[InvestmentAccountId]],
      from: LocalDate,
      to: LocalDate,
      base: CurrencyCode
  ): IO[PortfolioError, PerformanceReport] =
    analyticsService.performance(owner, accounts, from, to, base)

  def income(
      owner: Subject,
      accounts: Option[List[InvestmentAccountId]],
      from: LocalDate,
      to: LocalDate,
      base: CurrencyCode
  ): IO[PortfolioError, IncomeSummary] =
    analyticsService.income(owner, accounts, from, to, base)

  def realized(
      owner: Subject,
      accounts: Option[List[InvestmentAccountId]],
      from: LocalDate,
      to: LocalDate,
      base: CurrencyCode
  ): IO[PortfolioError, RealizedReport] =
    analyticsService.realized(owner, accounts, from, to, base)

  def accountValues(
      owner: Subject,
      asOf: LocalDate,
      base: CurrencyCode
  ): IO[PortfolioError, Map[InvestmentAccountId, BigDecimal]] =
    analyticsService.accountValues(owner, asOf, base)

  def allocation(
      owner: Subject,
      taxonomy: String,
      asOf: LocalDate,
      base: CurrencyCode
  ): IO[PortfolioError, List[Slice]] =
    analyticsService.allocation(owner, taxonomy, asOf, base)

  def setTargets(
      owner: Subject,
      taxonomy: Taxonomy,
      targets: List[(Title, Bps)]
  ): IO[PortfolioError, List[AllocationTarget]] =
    analyticsService.setTargets(owner, taxonomy, targets)

  def drift(
      owner: Subject,
      taxonomy: Taxonomy,
      asOf: LocalDate,
      base: CurrencyCode
  ): IO[PortfolioError, List[CategoryDrift]] =
    analyticsService.drift(owner, taxonomy, asOf, base)

  def rebalance(
      owner: Subject,
      taxonomy: Taxonomy,
      newCash: BigDecimal,
      rebalanceMode: RebalanceMode,
      asOf: LocalDate,
      base: CurrencyCode
  ): IO[PortfolioError, List[RebalanceTrade]] =
    analyticsService.rebalance(owner, taxonomy, newCash, rebalanceMode, asOf, base)

  def createLimit(
      owner: Subject,
      createLimitRequest: CreateLimitRequest
  ): IO[PortfolioError, ContributionLimit] =
    analyticsService.createLimit(owner, createLimitRequest)

  def deleteLimit(owner: Subject, limitId: LimitId): IO[PortfolioError, Unit] =
    analyticsService.deleteLimit(owner, limitId)

  def limits(owner: Subject, base: CurrencyCode): IO[PortfolioError, List[LimitProgress]] =
    analyticsService.limits(owner, base)

}

object PortfolioService {

  /**
    * `quotes` may hold those of other assets; the two latest of each are enough.
    */
  def watched(asset: Asset, addedAt: Instant, quotes: List[Quote]): WatchedAsset = {
    val ownQuotes = quotes.filter(_.assetId == asset.id).sortBy(_.date).reverse
    val change    = ownQuotes match {
      case lastQuote :: previousQuote :: _ if previousQuote.close > 0 =>
        Some(
          ((lastQuote.close - previousQuote.close) / previousQuote.close * 100)
            .setScale(2, BigDecimal.RoundingMode.HALF_EVEN)
        )
      case _ => None
    }
    WatchedAsset(
      asset,
      addedAt,
      ownQuotes.headOption.map(_.close),
      ownQuotes.headOption.map(_.date),
      change
    )
  }

  /**
    * Most assets of their own that one user has the prices loaded for. Each has a request to a
    * provider every day.
    */
  private[portfolio] val MaxPriceSourcesPerUser = 50

  private[portfolio] val MaxPriceYears = 5L

  val layer: URLayer[
    InvestmentAccountRepository & MarketRepository & ActivityRepository & PortfolioPlanRepository &
      PriceSourceRepository,
    PortfolioService
  ] = ZLayer.derive[PortfolioService]

}
