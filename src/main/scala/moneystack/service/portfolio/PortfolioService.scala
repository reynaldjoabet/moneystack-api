package moneystack.service.portfolio

import java.time.{Instant, LocalDate, ZoneOffset}

import scala.collection.immutable.SortedSet

import zio.*

import moneystack.http.request.portfolio.{
  NewActivity,
  NewAsset,
  NewInvestmentAccount,
  NewLimit,
  NewPriceSource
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

  import PortfolioService.*

  // ---- accounts ----

  def accounts(owner: Subject): UIO[List[InvestmentAccount]] = accountRepository.list(owner)

  def createAccount(
      owner: Subject,
      newInvestmentAccount: NewInvestmentAccount
  ): UIO[InvestmentAccount] =
    for {
      id                       <- newId
      now                      <- Clock.instant
      createdInvestmentAccount <- accountRepository.create(
                                    InvestmentAccount(
                                      InvestmentAccountId.assume(id),
                                      owner,
                                      newInvestmentAccount.name,
                                      newInvestmentAccount.kind,
                                      newInvestmentAccount.tracking.getOrElse(Tracking.Activities),
                                      newInvestmentAccount.currency,
                                      newInvestmentAccount.group,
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
      _ <- accountRepository.upsertSnapshot(balanceSnapshot)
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
      quotes   <- market.recentQuotes(followed.map((asset, _) => asset.id), today, 2)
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
    newAsset(requestedAsset, shared = false).flatMap(market.createOwn(owner, _))

  /**
    * Adds an asset for all users. Whoever has one of their own with this symbol keeps it.
    */
  def createSharedAsset(requestedAsset: NewAsset): IO[PortfolioError, Asset] =
    newAsset(requestedAsset, shared = true).flatMap(asset =>
      market.createShared(asset).someOrFail(PortfolioError.DuplicateSymbol(asset.symbol))
    )

  private def newAsset(requestedAsset: NewAsset, shared: Boolean): UIO[Asset] =
    (newId <*> Clock.instant).map((id, now) =>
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
             categories.map((_, weightBps) => weightBps.value).sum <= 10_000 && !categories.exists(
               (_, weightBps) => weightBps.value == 0
             ),
             PortfolioError.InvalidTargets(
               "category weights must be positive and total at most 10000 bps"
             )
           )
      _ <- check(
             categories.map((category, _) => category).distinct.size == categories.size,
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

  // ---- where prices are loaded from ----

  /**
    * None when the asset has none, or when `user` can't use the asset.
    */
  def priceSource(user: Subject, assetId: AssetId): UIO[Option[PriceSource]] =
    market
      .assetsById(user, List(assetId))
      .flatMap(assets => if (assets.isEmpty) ZIO.none else priceSources.find(assetId))

  /**
    * Loads the prices of an asset that all users share every day from now on.
    */
  def setSharedPriceSource(
      assetId: AssetId,
      newPriceSource: NewPriceSource
  ): IO[PortfolioError, PriceSource] =
    allShared(List(assetId)) *> checkedPriceSource(assetId, newPriceSource).tap(priceSources.save)

  def setOwnPriceSource(
      owner: Subject,
      assetId: AssetId,
      newPriceSource: NewPriceSource
  ): IO[PortfolioError, PriceSource] =
    ownAsset(owner, assetId) *> checkedPriceSource(assetId, newPriceSource).tap(source =>
      priceSources
        .saveOwn(owner, source, MaxPriceSourcesPerUser)
        .flatMap(check(_, PortfolioError.TooManyPriceSources))
    )

  private def checkedPriceSource(
      assetId: AssetId,
      newPriceSource: NewPriceSource
  ): IO[PortfolioError, PriceSource] =
    for {
      now     <- Clock.instant
      today    = now.atZone(ZoneOffset.UTC).toLocalDate
      earliest = today.minusYears(MaxPriceYears)
      since    = newPriceSource.since.getOrElse(today.minusYears(1))
      _       <- check(
             !since.isBefore(earliest) && !since.isAfter(today),
             PortfolioError.InvalidInput(s"since should be between $earliest and $today")
           )
    } yield PriceSource(
      assetId,
      newPriceSource.provider,
      newPriceSource.symbol,
      since,
      None,
      None,
      None
    )

  def deleteSharedPriceSource(assetId: AssetId): IO[PortfolioError, Unit] =
    allShared(List(assetId)) *> deletePriceSource(assetId)

  def deleteOwnPriceSource(owner: Subject, assetId: AssetId): IO[PortfolioError, Unit] =
    ownAsset(owner, assetId) *> deletePriceSource(assetId)

  private def deletePriceSource(assetId: AssetId): IO[PortfolioError, Unit] =
    priceSources.delete(assetId).flatMap(check(_, PortfolioError.AssetNotFound(assetId)))

  def addFxRates(fxQuotes: List[FxQuote]): IO[PortfolioError, Int] =
    check(
      !fxQuotes.exists(rate => rate.from == rate.to || rate.rate <= 0),
      PortfolioError.InvalidInput("rates need two different currencies and a positive rate")
    ) *> market.upsertFxRates(fxQuotes).as(fxQuotes.size)

  // ---- loading ----

  /**
    * The owner's accounts (optionally a subset), their data, and the pricing context in `base`.
    * Only the assets, prices and exchange rates that are used are loaded, however many there are.
    *
    * @param valuedIn
    *   the days a caller values positions on. None when it only needs the books: those have the
    *   prices that were paid
    *
    * @param alsoIn
    *   currencies to convert to and from `base`, besides those of the data
    */
  private def loadScope(
      owner: Subject,
      subset: Option[List[InvestmentAccountId]],
      base: CurrencyCode,
      valuedIn: Option[Period],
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
        activityRepository.forAccounts(ids) <&> accountRepository.snapshots(ids)
      held              = activities.flatMap(_.assetId).distinct
      valued            = valuedIn.toList.flatMap(period => List(period.from, period.to))
      priced            = valued ++ activities.filter(ActivityReplay.needsQuote).map(_.date)
      (assets, quotes) <-
        market.assetsById(owner, held) <&>
          Period.around(priced).fold(ZIO.succeed(Nil))(market.quotes(held, _))
      currencies =
        chosenInvestmentAccounts.map(_.currency) ++ activities.map(_.currency) ++ assets.map(
          _.currency
        ) ++ alsoIn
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
      activityRepository.between(ids, from, to, limit)
    }

  private def buildActivity(
      owner: Subject,
      activityId: ActivityId,
      newActivity: NewActivity,
      createdAt: Instant
  ): IO[PortfolioError, Activity] =
    for {
      investmentAccount <- ownedAccount(owner, newActivity.accountId)
      _                 <- check(
             investmentAccount.tracking == Tracking.Activities,
             PortfolioError.WrongTracking(investmentAccount.id, "activities")
           )
      _ <-
        check(investmentAccount.active, PortfolioError.InvalidActivity("the account is inactive"))
      _     <- ZIO.foreachDiscard(newActivity.counterAccountId)(ownedAccount(owner, _))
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
  private def changeActivities[A](
      owner: Subject,
      investmentAccountId: InvestmentAccountId,
      change: List[Activity] => List[Activity],
      createdAssets: List[Asset] = Nil
  )(write: DbTx ?=> Either[PortfolioError, A]): IO[PortfolioError, A] =
    loadScope(owner, Some(List(investmentAccountId)), CurrencyCode.USD, None).flatMap {
      (_, replayContext) =>
        activityRepository.change(investmentAccountId) { currentActivities =>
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

  def addActivity(owner: Subject, newActivity: NewActivity): IO[PortfolioError, Activity] =
    for {
      id             <- newId
      now            <- Clock.instant
      activity       <- buildActivity(owner, ActivityId.assume(id), newActivity, now)
      storedActivity <- changeActivities(owner, activity.accountId, _ :+ activity)(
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
      built            <- buildActivity(owner, activityId, newActivity, existingActivity.createdAt)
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
      .flatMap(accounts => activityRepository.find(activityId, accounts.map(_.id)))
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
        activityRepository.forAccounts(List(investmentAccountId)).map(_.map(_.importKey).toSet)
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

  // ---- read models ----

  def holdings(
      owner: Subject,
      accounts: Option[List[InvestmentAccountId]],
      asOf: LocalDate,
      base: CurrencyCode
  ): IO[PortfolioError, Holdings] =
    for {
      (valuationScope, replayContext) <- loadScope(owner, accounts, base, Some(Period(asOf, asOf)))
      accountBooks                    <- books(valuationScope, replayContext, asOf)
      positions                       <- fromEither(Valuation.holdings(accountBooks, replayContext, asOf))
      day                             <- fromEither(Valuation.dailyValues(valuationScope, replayContext, asOf, asOf))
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
      _                               <- checkPeriod(from, to)
      (valuationScope, replayContext) <- loadScope(owner, accounts, base, Some(Period(from, to)))
      series                          <-
        PortfolioChecks.fromEither(Valuation.dailyValues(valuationScope, replayContext, from, to))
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
      (valuationScope, replayContext) <- loadScope(owner, None, base, Period.around(dates))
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
      _                               <- checkPeriod(from, to)
      (valuationScope, replayContext) <- loadScope(owner, accounts, base, None)
      accountBooks                    <- books(valuationScope, replayContext, LocalDate.MAX)
    } yield Analytics.income(accountBooks.flatMap(_.income), from, to, to)

  def realized(
      owner: Subject,
      accounts: Option[List[InvestmentAccountId]],
      from: LocalDate,
      to: LocalDate,
      base: CurrencyCode
  ): IO[PortfolioError, RealizedReport] =
    for {
      _                               <- checkPeriod(from, to)
      (valuationScope, replayContext) <- loadScope(owner, accounts, base, None)
      accountBooks                    <- books(valuationScope, replayContext, to)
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
    loadScope(owner, None, base, Some(Period(asOf, asOf))).flatMap {
      (valuationScope, replayContext) =>
        ZIO
          .foreach(valuationScope.accounts)(investmentAccount =>
            fromEither(
              Valuation
                .dailyValues(
                  ValuationScope(
                    List(investmentAccount),
                    valuationScope.activities,
                    valuationScope.snapshots
                  ),
                  replayContext,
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
      allInvestmentAccounts <- accountRepository.list(owner)
      _                     <- ZIO.foreachDiscard(newLimit.accountIds.distinct)(id =>
             found(allInvestmentAccounts.find(_.id == id), PortfolioError.AccountNotFound(id))
           )
      id                       <- newId
      createdContributionLimit <- portfolioPlanRepository.createLimit(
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
    portfolioPlanRepository
      .deleteLimit(owner, limitId)
      .flatMap(deleted => check(deleted, PortfolioError.LimitNotFound(limitId)))

  def limits(owner: Subject, base: CurrencyCode): IO[PortfolioError, List[LimitProgress]] =
    for {
      contributionLimits              <- portfolioPlanRepository.limits(owner)
      (valuationScope, replayContext) <-
        loadScope(owner, None, base, None, alsoIn = contributionLimits.map(_.currency))
      accountBooks    <- books(valuationScope, replayContext, LocalDate.MAX)
      limitProgresses <-
        ZIO.foreach(contributionLimits)(contributionLimit =>
          fromEither(
            Analytics.limitProgress(contributionLimit, accountBooks, replayContext.fx, base)
          )
        )
    } yield limitProgresses

  private def checkPeriod(from: LocalDate, to: LocalDate): IO[PortfolioError, Unit] =
    check(!from.isAfter(to), PortfolioError.InvalidPeriod(from, to))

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
  private val MaxPriceSourcesPerUser = 50

  private val MaxPriceYears = 5L

  val layer: URLayer[
    InvestmentAccountRepository & MarketRepository & ActivityRepository & PortfolioPlanRepository &
      PriceSourceRepository,
    PortfolioService
  ] = ZLayer.derive[PortfolioService]

}
