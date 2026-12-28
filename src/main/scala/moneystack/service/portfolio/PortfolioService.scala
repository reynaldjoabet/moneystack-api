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
import Checks.*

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

  def createAccount(owner: Subject, b: NewAccount): UIO[InvestmentAccount] =
    for {
      id  <- uuid
      now <- Clock.instant
      a   <- accountsRepo.create(
             InvestmentAccount(
               InvestmentAccountId.assume(id),
               owner,
               b.name,
               b.kind,
               b.tracking.getOrElse(Tracking.Activities),
               b.currency,
               b.group,
               active = true,
               now
             )
           )
    } yield a

  def setAccountActive(
      owner: Subject,
      id: InvestmentAccountId,
      active: Boolean
  ): UIO[Option[InvestmentAccount]] =
    accountsRepo.setActive(owner, id, active)

  def recordBalance(owner: Subject, s: BalanceSnapshot): IO[PortfolioError, BalanceSnapshot] =
    for {
      a <- owned(owner, s.accountId)
      _ <- check(a.tracking == Tracking.Balances, PortfolioError.WrongTracking(a.id, "balances"))
      _ <- accountsRepo.upsertSnapshot(s)
    } yield s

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
      ws <- market.watchlist(owner)
      qs <- market.recentQuotes(ws.map(_._1.id), today, 2)
    } yield ws.map((a, since) => watched(a, since, qs))

  def watch(owner: Subject, id: AssetId): IO[PortfolioError, Unit] =
    Clock.instant
      .flatMap(market.watch(owner, id, _))
      .flatMap(ok => check(ok, PortfolioError.AssetNotFound(id)))

  def unwatch(owner: Subject, id: AssetId): IO[PortfolioError, Unit] =
    market.unwatch(owner, id).flatMap(ok => check(ok, PortfolioError.AssetNotFound(id)))

  /**
    * Adds an asset that only `owner` sees and uses.
    */
  def createOwnAsset(owner: Subject, b: NewAsset): IO[PortfolioError, Asset] =
    newAsset(b, shared = false).tap(market.createOwn(owner, _))

  /**
    * Adds an asset for all users. Whoever has one of their own with this symbol keeps it.
    */
  def createSharedAsset(b: NewAsset): IO[PortfolioError, Asset] =
    newAsset(b, shared = true).tap(a =>
      market.createShared(a).flatMap(check(_, PortfolioError.DuplicateSymbol(a.symbol)))
    )

  private def newAsset(b: NewAsset, shared: Boolean): UIO[Asset] =
    (uuid <*> Clock.instant).map((id, now) =>
      Asset(AssetId.assume(id), b.symbol, b.name, b.kind, b.currency, now, shared)
    )

  /**
    * Only for an asset that all users share.
    */
  def classifyShared(
      asset: AssetId,
      taxonomy: Taxonomy,
      categories: List[(Title, Bps)]
  ): IO[PortfolioError, List[Classification]] =
    allShared(List(asset)) *> classify(asset, taxonomy, categories)

  def classifyOwn(
      owner: Subject,
      asset: AssetId,
      taxonomy: Taxonomy,
      categories: List[(Title, Bps)]
  ): IO[PortfolioError, List[Classification]] =
    ownAsset(owner, asset) *> classify(asset, taxonomy, categories)

  private def allShared(ids: List[AssetId]): IO[PortfolioError, Unit] =
    market
      .sharedAmong(ids.distinct)
      .flatMap(shared =>
        ZIO.foreachDiscard(ids.find(!shared(_)))(id => ZIO.fail(PortfolioError.AssetNotFound(id)))
      )

  private def ownAsset(owner: Subject, id: AssetId): IO[PortfolioError, Unit] =
    market.isOwn(owner, id).flatMap(check(_, PortfolioError.AssetNotFound(id)))

  private def classify(
      asset: AssetId,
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
      cs = categories.map((c, w) => Classification(asset, taxonomy, c, w))
      _ <- market.classify(asset, taxonomy, cs)
    } yield cs

  /**
    * Only for assets that all users share.
    */
  def addSharedQuotes(qs: List[Quote]): IO[PortfolioError, Int] =
    allShared(qs.map(_.assetId)) *> addQuotes(qs)

  /**
    * The prices of an asset of their own: nobody else sets them.
    */
  def addOwnQuotes(owner: Subject, asset: AssetId, qs: List[ClosePrice]): IO[PortfolioError, Int] =
    ownAsset(owner, asset) *> addQuotes(qs.map(q => Quote(asset, q.date, q.close)))

  private def addQuotes(qs: List[Quote]): IO[PortfolioError, Int] =
    for {
      _ <-
        check(!qs.exists(_.close < 0), PortfolioError.InvalidInput("prices must not be negative"))
      _ <- market.upsertQuotes(qs)
    } yield qs.size

  def addFxRates(rs: List[FxRate]): IO[PortfolioError, Int] =
    check(
      !rs.exists(r => r.from == r.to || r.rate <= 0),
      PortfolioError.InvalidInput("rates need two different currencies and a positive rate")
    ) *> market.upsertFx(rs).as(rs.size)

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
      ids            = chosen.map(_.id)
      (acts, snaps) <- activityRepo.forAccounts(ids) <&> accountsRepo.snapshots(ids)
      held           = acts.flatMap(_.assetId).distinct
      prices         = valuedOn
                 .filterNot(_ => acts.exists(Engine.needsQuoteHistory))
                 .fold(market.quotes(held))(market.latestQuotes(held, _))
      (assets, quotes) <- market.assetsById(owner, held) <&> prices
      currencies        =
        chosen.map(_.currency) ++ acts.map(_.currency) ++ assets.map(_.currency) ++ alsoIn
      rates <- market.fxRates(base, currencies)
    } yield (
      Scope(chosen, acts.groupBy(_.accountId), snaps.groupBy(_.accountId)),
      Engine.Context(assets.map(a => a.id -> a).toMap, PriceTable(quotes), FxTable(rates), base)
    )

  private def books(
      scope: Scope,
      ctx: Engine.Context,
      asOf: LocalDate
  ): IO[PortfolioError, List[Book]] =
    ZIO.foreach(scope.accounts.filter(_.tracking == Tracking.Activities))(a =>
      from(
        Engine.replay(
          a.id,
          scope.activities.getOrElse(a.id, Nil).filter(!_.date.isAfter(asOf)),
          ctx
        )
      )
    )

  // ---- activities ----

  def activities(
      owner: Subject,
      account: Option[InvestmentAccountId],
      from: LocalDate,
      to: LocalDate,
      limit: Int
  ): UIO[List[Activity]] =
    accountsRepo.list(owner).flatMap { all =>
      val ids = account.fold(all.map(_.id))(id => all.filter(_.id == id).map(_.id))
      activityRepo.between(ids, from, to, limit)
    }

  private def build(
      owner: Subject,
      id: ActivityId,
      b: NewActivity,
      createdAt: Instant
  ): IO[PortfolioError, Activity] =
    for {
      acct <- owned(owner, b.accountId)
      _    <- check(
             acct.tracking == Tracking.Activities,
             PortfolioError.WrongTracking(acct.id, "activities")
           )
      _     <- check(acct.active, PortfolioError.InvalidActivity("the account is inactive"))
      _     <- ZIO.foreachDiscard(b.counterAccountId)(owned(owner, _))
      asset <- (b.assetId, b.symbol) match {
                 case (Some(a), _)    => ZIO.some(a)
                 case (None, Some(s)) =>
                   market
                     .assetsBySymbol(owner, List(s))
                     .flatMap(as =>
                       found(as.headOption, PortfolioError.InvalidActivity(s"unknown symbol $s"))
                     )
                     .map(a => Some(a.id))
                 case (None, None) => ZIO.none
               }
    } yield Activity(
      id,
      b.accountId,
      asset,
      b.kind,
      b.date,
      b.quantity,
      b.unitPrice,
      b.amount,
      b.fee.getOrElse(BigDecimal(0)),
      b.currency,
      b.external.getOrElse(false),
      b.counterAccountId,
      b.note,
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
      account: InvestmentAccountId,
      change: List[Activity] => List[Activity],
      created: List[Asset] = Nil
  )(write: DbTx ?=> Either[PortfolioError, A]): IO[PortfolioError, A] =
    load(owner, Some(List(account)), CurrencyCode.USD).flatMap { (_, ctx) =>
      activityRepo.change(account) { current =>
        val changed = change(current)
        // Read again: `change` can bring new ones, and so can a request at the same moment
        val used   = MarketRepository.usable(owner, changed.flatMap(_.assetId).distinct)
        val assets = (used ++ created).map(a => a.id -> a).toMap
        // Validation is about quantities, not values, so missing FX rates must not block it.
        Engine
          .replay(account, changed, ctx.copy(assets = assets, fx = FxTable.unity))
          .map(_ => ())
      }(write)
    }

  def addActivity(owner: Subject, b: NewActivity): IO[PortfolioError, Activity] =
    for {
      id  <- uuid
      now <- Clock.instant
      a   <- build(owner, ActivityId.assume(id), b, now)
      out <- replayed(owner, a.accountId, _ :+ a)(Right(ActivityRepository.insert(a)))
    } yield out

  def updateActivity(owner: Subject, id: ActivityId, b: NewActivity): IO[PortfolioError, Activity] =
    for {
      existing <- findActivity(owner, id)
      built    <- build(owner, id, b, existing.createdAt)
      a         = built.copy(importKey = existing.importKey)
      _        <- check(
             a.accountId == existing.accountId,
             PortfolioError.InvalidActivity("an activity can't move between accounts")
           )
      written <- replayed(owner, a.accountId, _.map(x => if (x.id == id) a else x))(
                   Right(ActivityRepository.replace(a))
                 )
      out <- found(written, PortfolioError.ActivityNotFound(id))
    } yield out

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
      .flatMap(as => activityRepo.find(id, as.map(_.id)))
      .flatMap(found(_, PortfolioError.ActivityNotFound(id)))

  def importCsv(
      owner: Subject,
      account: InvestmentAccountId,
      csv: String,
      dryRun: Boolean
  ): IO[PortfolioError, ImportReport] = {
    val parsed = CsvImport.parse(csv)
    for {
      acct <- owned(owner, account)
      _    <- check(
             acct.tracking == Tracking.Activities,
             PortfolioError.WrongTracking(acct.id, "activities")
           )
      _       <- check(parsed.errors.isEmpty, PortfolioError.ImportFailed(parsed.errors))
      symbols  = parsed.rows.flatMap(r => r.symbol.map(_ -> r.currency)).distinctBy(_._1)
      known   <- market.assetsBySymbol(owner, symbols.map(_._1))
      missing  = symbols.filterNot(s => known.exists(_.symbol == s._1))
      now     <- Clock.instant
      created <-
        ZIO.foreach(missing)((s, c) =>
          uuid.map(id =>
            Asset(
              AssetId.assume(id),
              s,
              Title.assume(s),
              AssetKind.Other,
              c,
              now,
              shared = false
            )
          )
        )
      catalogue = known ++ created
      bySymbol  = catalogue.map(a => (a.symbol: String) -> a.id).toMap
      rows     <- ZIO.foreach(parsed.rows)(r =>
                uuid.map(id =>
                  Activity(
                    ActivityId.assume(id),
                    account,
                    r.symbol.flatMap(s => bySymbol.get(s)),
                    r.kind,
                    r.date,
                    r.quantity,
                    r.unitPrice,
                    r.amount,
                    r.fee,
                    r.currency,
                    r.external,
                    None,
                    r.note,
                    Some(r.key(account)),
                    now
                  )
                )
              )
      existing <- activityRepo.forAccounts(List(account)).map(_.map(_.importKey).toSet)
      fresh     = rows.filterNot(r => existing(r.importKey)).distinctBy(_.importKey)
      _        <- ZIO.foreachDiscard(fresh)(a =>
             from(Engine.validate(a, catalogue.map(x => x.id -> x).toMap))
           )
      inserted <-
        if (dryRun) ZIO.succeed(fresh)
        else
          // Another import may have added some of them since
          replayed(
            owner,
            account,
            now => {
              val known = now.map(_.importKey).toSet
              now ++ fresh.filterNot(r => known(r.importKey))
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
      (scope, ctx) <- load(owner, accounts, base, Some(asOf))
      bs           <- books(scope, ctx, asOf)
      hs           <- from(Valuation.holdings(bs, ctx, asOf))
      day          <- from(Valuation.series(scope, ctx, asOf, asOf))
    } yield {
      val inv   = hs.map(_.marketValueBase).sum
      val total = day.lastOption.fold(BigDecimal(0))(_.total)
      Holdings(
        asOf,
        base,
        hs,
        money(total - inv),
        money(inv),
        money(total),
        money(hs.map(_.costBase).sum),
        money(hs.map(_.unrealizedBase).sum)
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
      _            <- period(from, to)
      (scope, ctx) <- load(owner, accounts, base)
      series       <- Checks.from(Valuation.series(scope, ctx, from, to))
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
      (scope, ctx) <- load(owner, None, base)
      values       <- Checks.from(Valuation.on(scope, ctx, dates))
    } yield values.map(value => value.date -> value.total).toMap

  def performance(
      owner: Subject,
      accounts: Option[List[InvestmentAccountId]],
      from: LocalDate,
      to: LocalDate,
      base: CurrencyCode
  ): IO[PortfolioError, PerformanceReport] =
    history(owner, accounts, from, to, base).map(s =>
      PerformanceReport(base, Performance.measure(s), Performance.curve(s))
    )

  def income(
      owner: Subject,
      accounts: Option[List[InvestmentAccountId]],
      from: LocalDate,
      to: LocalDate,
      base: CurrencyCode
  ): IO[PortfolioError, IncomeSummary] =
    for {
      _            <- period(from, to)
      (scope, ctx) <- load(owner, accounts, base)
      bs           <- books(scope, ctx, LocalDate.MAX)
    } yield Analytics.income(bs.flatMap(_.income), from, to, to)

  def realized(
      owner: Subject,
      accounts: Option[List[InvestmentAccountId]],
      from: LocalDate,
      to: LocalDate,
      base: CurrencyCode
  ): IO[PortfolioError, RealizedReport] =
    for {
      _            <- period(from, to)
      (scope, ctx) <- load(owner, accounts, base)
      bs           <- books(scope, ctx, to)
    } yield {
      val ds = bs.flatMap(_.disposals).filter(d => !d.date.isBefore(from)).sortBy(_.date)
      RealizedReport(
        base,
        ds,
        money(ds.map(_.proceedsBase).sum),
        money(ds.map(_.costBase).sum),
        money(ds.map(_.realizedBase).sum)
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
    load(owner, None, base, Some(asOf)).flatMap { (scope, ctx) =>
      ZIO
        .foreach(scope.accounts)(a =>
          from(Valuation.series(Scope(List(a), scope.activities, scope.snapshots), ctx, asOf, asOf))
            .map(s => a.id -> s.lastOption.fold(BigDecimal(0))(_.total))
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
      h  <- holdings(owner, None, asOf, base)
      cs <- market.classifications(h.positions.map(_.assetId).distinct)
    } yield Analytics.allocation(h.positions, h.cash, taxonomy, cs)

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
      _  <- from(Analytics.validateTargets(targets.map((c, w) => (c: String) -> (w.value: Int))))
      ts <- ZIO.foreach(targets)((c, w) =>
              uuid.map(id => AllocationTarget(TargetId.assume(id), owner, taxonomy, c, w))
            )
      _ <- plans.setTargets(owner, taxonomy, ts)
    } yield ts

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
      _  <- check(newCash >= 0, PortfolioError.InvalidInput("new cash must not be negative"))
      s  <- slices(owner, taxonomy.value, asOf, base)
      ts <- plans.targets(owner, taxonomy)
      _  <-
        check(ts.nonEmpty, PortfolioError.InvalidTargets(s"no targets set for ${taxonomy.value}"))
    } yield Analytics.rebalance(s, ts, newCash, mode)

  // ---- contribution limits ----

  def createLimit(owner: Subject, b: NewLimit): IO[PortfolioError, ContributionLimit] =
    for {
      _ <- check(
             b.year >= 1900 && b.year <= 2200,
             PortfolioError.InvalidInput("the year must be from 1900 to 2200")
           )
      _ <- check(
             isPositiveAmount(b.limitAmount),
             PortfolioError.InvalidInput("the limit must be positive")
           )
      _ <- check(
             b.accountIds.nonEmpty,
             PortfolioError.InvalidInput("a limit needs at least one account")
           )
      all <- accountsRepo.list(owner)
      _   <- ZIO.foreachDiscard(b.accountIds.distinct)(id =>
             found(all.find(_.id == id), PortfolioError.AccountNotFound(id))
           )
      id  <- uuid
      out <- plans.createLimit(
               ContributionLimit(
                 LimitId.assume(id),
                 owner,
                 b.name,
                 b.year,
                 b.limitAmount,
                 b.currency,
                 b.accountIds.distinct,
                 b.startDate,
                 b.endDate
               )
             )
    } yield out

  def deleteLimit(owner: Subject, id: LimitId): IO[PortfolioError, Unit] =
    plans
      .deleteLimit(owner, id)
      .flatMap(deleted => check(deleted, PortfolioError.LimitNotFound(id)))

  def limits(owner: Subject, base: CurrencyCode): IO[PortfolioError, List[LimitProgress]] =
    for {
      ls           <- plans.limits(owner)
      (scope, ctx) <- load(owner, None, base, alsoIn = ls.map(_.currency))
      bs           <- books(scope, ctx, LocalDate.MAX)
      out          <- ZIO.foreach(ls)(l => from(Analytics.limitProgress(l, bs, ctx.fx, base)))
    } yield out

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
