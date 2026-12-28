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

  def createAccount(owner: Subject, request: NewAccount): UIO[InvestmentAccount] =
    for {
      id      <- uuid
      now     <- Clock.instant
      created <- accountsRepo.create(
                   InvestmentAccount(
                     InvestmentAccountId.assume(id),
                     owner,
                     request.name,
                     request.kind,
                     request.tracking.getOrElse(Tracking.Activities),
                     request.currency,
                     request.group,
                     active = true,
                     now
                   )
                 )
    } yield created

  def setAccountActive(
      owner: Subject,
      id: InvestmentAccountId,
      active: Boolean
  ): UIO[Option[InvestmentAccount]] =
    accountsRepo.setActive(owner, id, active)

  def recordBalance(
      owner: Subject,
      snapshot: BalanceSnapshot
  ): IO[PortfolioError, BalanceSnapshot] =
    for {
      account <- owned(owner, snapshot.accountId)
      _       <- check(
             account.tracking == Tracking.Balances,
             PortfolioError.WrongTracking(account.id, "balances")
           )
      _ <- accountsRepo.upsertSnapshot(snapshot)
    } yield snapshot

  private def owned(
      owner: Subject,
      id: InvestmentAccountId
  ): IO[PortfolioError, InvestmentAccount] =
    accountsRepo
      .list(owner)
      .flatMap(all => found(all.find(_.id == id), PortfolioError.AccountNotFound(id)))

  // ---- market data ----

  /**
    * What all users share and what `owner` added, by symbol: `limit` of those after `after`.
    */
  def assets(owner: Subject, after: Option[Symbol], limit: Int): UIO[List[Asset]] =
    market.assets(owner, after, limit)

  // ---- watchlist ----

  /**
    * The assets `owner` follows, with their latest price up to `today`.
    */
  def watchlist(owner: Subject, today: LocalDate): UIO[List[WatchedAsset]] =
    for {
      followed <- market.watchlist(owner)
      quotes   <- market.recentQuotes(followed.map(_._1.id), today, 2)
    } yield followed.map((a, since) => watched(a, since, quotes))

  def watch(owner: Subject, id: AssetId): IO[PortfolioError, Unit] =
    Clock.instant
      .flatMap(market.watch(owner, id, _))
      .flatMap(ok => check(ok, PortfolioError.AssetNotFound(id)))

  def unwatch(owner: Subject, id: AssetId): IO[PortfolioError, Unit] =
    market.unwatch(owner, id).flatMap(ok => check(ok, PortfolioError.AssetNotFound(id)))

  /**
    * Adds an asset that only `owner` sees and uses.
    */
  def createOwnAsset(owner: Subject, request: NewAsset): IO[PortfolioError, Asset] =
    newAsset(request, shared = false).tap(market.createOwn(owner, _))

  /**
    * Adds an asset for all users. Whoever has one of their own with this symbol keeps it.
    */
  def createSharedAsset(request: NewAsset): IO[PortfolioError, Asset] =
    newAsset(request, shared = true).tap(asset =>
      market.createShared(asset).flatMap(check(_, PortfolioError.DuplicateSymbol(asset.symbol)))
    )

  private def newAsset(request: NewAsset, shared: Boolean): UIO[Asset] =
    (uuid <*> Clock.instant).map((id, now) =>
      Asset(
        AssetId.assume(id),
        request.symbol,
        request.name,
        request.kind,
        request.currency,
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

  private def allShared(ids: List[AssetId]): IO[PortfolioError, Unit] =
    market
      .sharedAmong(ids.distinct)
      .flatMap(shared =>
        ZIO.foreachDiscard(ids.find(!shared(_)))(id => ZIO.fail(PortfolioError.AssetNotFound(id)))
      )

  private def ownAsset(owner: Subject, id: AssetId): IO[PortfolioError, Unit] =
    market.isOwn(owner, id).flatMap(check(_, PortfolioError.AssetNotFound(id)))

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

  def addFxRates(rates: List[FxRate]): IO[PortfolioError, Int] =
    check(
      !rates.exists(rate => rate.from == rate.to || rate.rate <= 0),
      PortfolioError.InvalidInput("rates need two different currencies and a positive rate")
    ) *> market.upsertFx(rates).as(rates.size)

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
      all    <- accountsRepo.list(owner)
      chosen <-
        subset.fold(ZIO.succeed(all))(ids =>
          ZIO.foreach(ids)(id => found(all.find(_.id == id), PortfolioError.AccountNotFound(id)))
        )
      ids                      = chosen.map(_.id)
      (activities, snapshots) <- activityRepo.forAccounts(ids) <&> accountsRepo.snapshots(ids)
      held                     = activities.flatMap(_.assetId).distinct
      prices                   = valuedOn
                 .filterNot(_ => activities.exists(Engine.needsQuoteHistory))
                 .fold(market.quotes(held))(market.latestQuotes(held, _))
      (assets, quotes) <- market.assetsById(owner, held) <&> prices
      currencies        =
        chosen.map(_.currency) ++ activities.map(_.currency) ++ assets.map(_.currency) ++ alsoIn
      rates <- market.fxRates(base, currencies)
    } yield (
      Scope(chosen, activities.groupBy(_.accountId), snapshots.groupBy(_.accountId)),
      Engine.Context(assets.map(a => a.id -> a).toMap, PriceTable(quotes), FxTable(rates), base)
    )

  private def books(
      scope: Scope,
      context: Engine.Context,
      asOf: LocalDate
  ): IO[PortfolioError, List[Book]] =
    ZIO.foreach(scope.accounts.filter(_.tracking == Tracking.Activities))(account =>
      from(
        Engine.replay(
          account.id,
          scope.activities.getOrElse(account.id, Nil).filter(!_.date.isAfter(asOf)),
          context
        )
      )
    )

  // ---- activities ----

  def activities(
      owner: Subject,
      accountId: Option[InvestmentAccountId],
      from: LocalDate,
      to: LocalDate,
      limit: Int
  ): UIO[List[Activity]] =
    accountsRepo.list(owner).flatMap { all =>
      val ids = accountId.fold(all.map(_.id))(id => all.filter(_.id == id).map(_.id))
      activityRepo.between(ids, from, to, limit)
    }

  private def build(
      owner: Subject,
      id: ActivityId,
      request: NewActivity,
      createdAt: Instant
  ): IO[PortfolioError, Activity] =
    for {
      account <- owned(owner, request.accountId)
      _       <- check(
             account.tracking == Tracking.Activities,
             PortfolioError.WrongTracking(account.id, "activities")
           )
      _     <- check(account.active, PortfolioError.InvalidActivity("the account is inactive"))
      _     <- ZIO.foreachDiscard(request.counterAccountId)(owned(owner, _))
      asset <- (request.assetId, request.symbol) match {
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
      id,
      request.accountId,
      asset,
      request.kind,
      request.date,
      request.quantity,
      request.unitPrice,
      request.amount,
      request.fee.getOrElse(BigDecimal(0)),
      request.currency,
      request.external.getOrElse(false),
      request.counterAccountId,
      request.note,
      None,
      createdAt
    )

  /**
    * Writes a change of the account's activities, after replaying the account with `change`
    * applied, so an edit can't leave a later sale unbacked.
    *
    * @param created
    *   assets that `write` adds, so they aren't there yet
    */
  private def replayed[A](
      owner: Subject,
      accountId: InvestmentAccountId,
      change: List[Activity] => List[Activity],
      created: List[Asset] = Nil
  )(write: DbTx ?=> Either[PortfolioError, A]): IO[PortfolioError, A] =
    load(owner, Some(List(accountId)), CurrencyCode.USD).flatMap { (_, context) =>
      activityRepo.change(accountId) { current =>
        val changed = change(current)
        // Read again: `change` can bring new ones, and so can a request at the same moment
        val used   = MarketRepository.usable(owner, changed.flatMap(_.assetId).distinct)
        val assets = (used ++ created).map(a => a.id -> a).toMap
        // Validation is about quantities, not values, so missing FX rates must not block it.
        Engine
          .replay(accountId, changed, context.copy(assets = assets, fx = FxTable.unity))
          .map(_ => ())
      }(write)
    }

  def addActivity(owner: Subject, request: NewActivity): IO[PortfolioError, Activity] =
    for {
      id       <- uuid
      now      <- Clock.instant
      activity <- build(owner, ActivityId.assume(id), request, now)
      stored   <- replayed(owner, activity.accountId, _ :+ activity)(
                  Right(ActivityRepository.insert(activity))
                )
    } yield stored

  def updateActivity(
      owner: Subject,
      id: ActivityId,
      request: NewActivity
  ): IO[PortfolioError, Activity] =
    for {
      existing <- findActivity(owner, id)
      built    <- build(owner, id, request, existing.createdAt)
      updated   = built.copy(importKey = existing.importKey)
      _        <- check(
             updated.accountId == existing.accountId,
             PortfolioError.InvalidActivity("an activity can't move between accounts")
           )
      written <- replayed(
                   owner,
                   updated.accountId,
                   _.map(activity => if (activity.id == id) updated else activity)
                 )(
                   Right(ActivityRepository.replace(updated))
                 )
      stored <- found(written, PortfolioError.ActivityNotFound(id))
    } yield stored

  def deleteActivity(owner: Subject, id: ActivityId): IO[PortfolioError, Unit] =
    for {
      existing <- findActivity(owner, id)
      _        <- replayed(owner, existing.accountId, _.filterNot(_.id == id))(
             Right(ActivityRepository.delete(id, existing.accountId))
           )
    } yield ()

  private def findActivity(owner: Subject, id: ActivityId): IO[PortfolioError, Activity] =
    accountsRepo
      .list(owner)
      .flatMap(accounts => activityRepo.find(id, accounts.map(_.id)))
      .flatMap(found(_, PortfolioError.ActivityNotFound(id)))

  def importCsv(
      owner: Subject,
      accountId: InvestmentAccountId,
      csv: String,
      dryRun: Boolean
  ): IO[PortfolioError, ImportReport] = {
    val parsed = CsvImport.parse(csv)
    for {
      investmentAccount <- owned(owner, accountId)
      _                 <- check(
             investmentAccount.tracking == Tracking.Activities,
             PortfolioError.WrongTracking(investmentAccount.id, "activities")
           )
      _       <- check(parsed.errors.isEmpty, PortfolioError.ImportFailed(parsed.errors))
      symbols  = parsed.rows.flatMap(row => row.symbol.map(_ -> row.currency)).distinctBy(_._1)
      known   <- market.assetsBySymbol(owner, symbols.map(_._1))
      missing  = symbols.filterNot((symbol, _) => known.exists(_.symbol == symbol))
      now     <- Clock.instant
      created <-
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
      catalogue = known ++ created
      bySymbol  = catalogue.map(asset => (asset.symbol: String) -> asset.id).toMap
      rows     <- ZIO.foreach(parsed.rows)(row =>
                uuid.map(id =>
                  Activity(
                    ActivityId.assume(id),
                    accountId,
                    row.symbol.flatMap(symbol => bySymbol.get(symbol)),
                    row.kind,
                    row.date,
                    row.quantity,
                    row.unitPrice,
                    row.amount,
                    row.fee,
                    row.currency,
                    row.external,
                    None,
                    row.note,
                    Some(row.key(accountId)),
                    now
                  )
                )
              )
      existing <- activityRepo.forAccounts(List(accountId)).map(_.map(_.importKey).toSet)
      fresh     = rows.filterNot(activity => existing(activity.importKey)).distinctBy(_.importKey)
      _        <- ZIO.foreachDiscard(fresh)(activity =>
             from(Engine.validate(activity, catalogue.map(asset => asset.id -> asset).toMap))
           )
      inserted <-
        if (dryRun) ZIO.succeed(fresh)
        else
          // Another import may have added some of them since
          replayed(
            owner,
            accountId,
            current => {
              val known = current.map(_.importKey).toSet
              current ++ fresh.filterNot(activity => known(activity.importKey))
            },
            created
          )(
            // In one transaction: a file that is refused adds no assets either
            MarketRepository
              .addOwn(owner, created)
              .map(_ => ActivityRepository.insertImported(fresh))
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
        .foreach(scope.accounts)(account =>
          from(
            Valuation
              .series(Scope(List(account), scope.activities, scope.snapshots), context, asOf, asOf)
          )
            .map(series => account.id -> series.lastOption.fold(BigDecimal(0))(_.total))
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
        ZIO.foreach(targets)((category, weight) =>
          uuid.map(id => AllocationTarget(TargetId.assume(id), owner, taxonomy, category, weight))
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
      mode: RebalanceMode,
      asOf: LocalDate,
      base: CurrencyCode
  ): IO[PortfolioError, List[RebalanceRow]] =
    for {
      _       <- check(newCash >= 0, PortfolioError.InvalidInput("new cash must not be negative"))
      current <- slices(owner, taxonomy.value, asOf, base)
      targets <- plans.targets(owner, taxonomy)
      _       <-
        check(
          targets.nonEmpty,
          PortfolioError.InvalidTargets(s"no targets set for ${taxonomy.value}")
        )
    } yield Analytics.rebalance(current, targets, newCash, mode)

  // ---- contribution limits ----

  def createLimit(owner: Subject, request: NewLimit): IO[PortfolioError, ContributionLimit] =
    for {
      _ <- check(
             request.year >= 1900 && request.year <= 2200,
             PortfolioError.InvalidInput("the year must be from 1900 to 2200")
           )
      _ <- check(
             isPositiveAmount(request.limitAmount),
             PortfolioError.InvalidInput("the limit must be positive")
           )
      _ <- check(
             request.accountIds.nonEmpty,
             PortfolioError.InvalidInput("a limit needs at least one account")
           )
      all <- accountsRepo.list(owner)
      _   <- ZIO.foreachDiscard(request.accountIds.distinct)(id =>
             found(all.find(_.id == id), PortfolioError.AccountNotFound(id))
           )
      id      <- uuid
      created <- plans.createLimit(
                   ContributionLimit(
                     LimitId.assume(id),
                     owner,
                     request.name,
                     request.year,
                     request.limitAmount,
                     request.currency,
                     request.accountIds.distinct,
                     request.startDate,
                     request.endDate
                   )
                 )
    } yield created

  def deleteLimit(owner: Subject, id: LimitId): IO[PortfolioError, Unit] =
    plans
      .deleteLimit(owner, id)
      .flatMap(deleted => check(deleted, PortfolioError.LimitNotFound(id)))

  def limits(owner: Subject, base: CurrencyCode): IO[PortfolioError, List[LimitProgress]] =
    for {
      contributionLimits <- plans.limits(owner)
      (scope, context)   <- load(owner, None, base, alsoIn = contributionLimits.map(_.currency))
      accountBooks       <- books(scope, context, LocalDate.MAX)
      progress           <- ZIO.foreach(contributionLimits)(limit =>
                    from(Analytics.limitProgress(limit, accountBooks, context.fx, base))
                  )
    } yield progress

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
