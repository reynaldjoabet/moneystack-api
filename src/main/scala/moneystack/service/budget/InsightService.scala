package moneystack.service.budget

import java.time.{LocalDate, YearMonth}

import zio.*

import moneystack.model.budget.*
import moneystack.model.money.CurrencyCode
import resourceserver.model.jose.Subject
import cats.syntax.all.*

/**
  * Analysis over the wallets a user can see: totals, category breakdowns, trends, period
  * comparison, cash flow, balances and their history, logging streaks and monthly recaps. Amounts
  * are in the requested currency. The reports are the shared pure functions in `Reports`; this
  * class loads what they read.
  */
final class InsightService(loader: BudgetDataLoader) {

  import InsightService.*

  /**
    * What the user sees, with the entries of `period`, added up from each of `starts` until the
    * next.
    */
  private def entries(
      user: Subject,
      period: Period,
      currency: CurrencyCode,
      starts: List[LocalDate],
      wallets: Option[List[WalletId]] = None,
      tags: Boolean = false
  ): IO[BudgetError, (BudgetSnapshot, List[Entry])] =
    loader
      .reference(user, List(currency))
      .flatMap(snapshot =>
        loader
          .entries(snapshot, period, currency, EntryGroups(EntryDays.From(starts), tags), wallets)
          .map(snapshot -> _)
      )

  def summary(
      user: Subject,
      period: Period,
      currency: CurrencyCode,
      wallets: Option[List[WalletId]]
  ): IO[BudgetError, Summary] =
    for {
      (snapshot, found) <- entries(user, period, currency, List(period.from), wallets)
      recorded          <- loader.recorded(snapshot, period, wallets)
    } yield Reports.summary(found, period, currency, recorded.values.sum)

  def categories(
      user: Subject,
      period: Period,
      kind: CategoryKind,
      currency: CurrencyCode,
      wallets: Option[List[WalletId]]
  ): IO[BudgetError, List[CategoryTotal]] =
    entries(user, period, currency, List(period.from), wallets).map((snapshot, found) =>
      Reports.byCategory(found, period, kind, snapshot.categories)
    )

  def trend(
      user: Subject,
      period: Period,
      bucket: Bucket,
      currency: CurrencyCode,
      wallets: Option[List[WalletId]]
  ): IO[BudgetError, List[TrendPoint]] = {
    // The first bucket can begin before the period
    val starts = Reports.trend(Nil, period, bucket).map(_.start).drop(1)
    entries(user, period, currency, period.from :: starts, wallets)
      .map((_, found) => Reports.trend(found, period, bucket))
  }

  def compare(
      user: Subject,
      period: Period,
      currency: CurrencyCode
  ): IO[BudgetError, List[CategoryChange]] = {
    val before = Reports.previousPeriod(period).from
    entries(user, Period(before, period.to), currency, List(before, period.from))
      .map((snapshot, found) => Reports.compare(found, period, snapshot.categories))
  }

  def cashflow(
      user: Subject,
      period: Period,
      currency: CurrencyCode
  ): IO[BudgetError, List[FlowLink]] =
    entries(user, period, currency, List(period.from)).map((snapshot, found) =>
      Reports.cashflow(found, period, snapshot.categories)
    )

  def balances(user: Subject, asOf: LocalDate, currency: CurrencyCode): IO[BudgetError, Balances] =
    loader.reference(user, List(currency)).flatMap { snapshot =>
      loader.moved(snapshot.wallets, asOf).flatMap { moved =>
        ZIO
          .fromEither(Reports.balances(snapshot.wallets, moved, asOf, snapshot.fx, currency))
          .map(found => Balances(asOf, currency, found, found.map(_.baseMinor).sum))
      }
    }

  /**
    * Total balance at each month end in the period, and at its end.
    */
  def balanceHistory(
      user: Subject,
      period: Period,
      currency: CurrencyCode
  ): IO[BudgetError, List[(LocalDate, Long)]] =
    loader.reference(user, List(currency)).flatMap { snapshot =>
      val dates =
        (Iterator
          .iterate(YearMonth.from(period.from))(_.plusMonths(1))
          .takeWhile(!_.isAfter(YearMonth.from(period.to)))
          .map(_.atEndOfMonth)
          .filter(!_.isAfter(period.to))
          .toList :+ period.to).distinct
      loader.movedUntil(snapshot.wallets, dates).flatMap { moves =>
        val changes = moves.groupMap(_._2)((walletId, _, delta) => walletId -> delta)
        // What each wallet moved in all by each date
        val moved = dates
          .scanLeft(Map.empty[WalletId, Long])((so, date) =>
            so |+| changes.getOrElse(date, Nil).toMap
          )
          .drop(1)
        ZIO.fromEither(dates.zip(moved).traverse { (date, moved) =>
          Reports
            .balances(snapshot.wallets, moved, date, snapshot.fx, currency)
            .map(balances => date -> balances.map(_.baseMinor).sum)
        })
      }
    }

  def streak(user: Subject, today: LocalDate): UIO[Streak] =
    loader.loggedDays(user).map(Reports.streak(_, today))

  /**
    * Spending under each of `tagIds` (all of the user's when empty), as in [[Reports.byTag]]. With
    * `transfers`, tagged transfers count as spending too, such as money moved to savings.
    */
  def tags(
      user: Subject,
      period: Period,
      tagIds: List[TagId],
      currency: CurrencyCode,
      transfers: Boolean
  ): IO[BudgetError, List[TagTotal]] =
    for {
      owned             <- loader.tags(user)
      (snapshot, found) <- entries(user, period, currency, List(period.from), tags = true)
      moved             <-
        if (transfers) loader.taggedTransfers(snapshot, period, currency) else ZIO.succeed(Nil)
      chosen = if (tagIds.isEmpty) owned else owned.filter(t => tagIds.contains(t.id))
    } yield Reports.byTag(found ++ moved, period, chosen)

  def recap(user: Subject, month: YearMonth, currency: CurrencyCode): IO[BudgetError, Recap] = {
    val before = month.minusMonths(1).atDay(1)
    val asked  = Period(month.atDay(1), month.atEndOfMonth)
    for {
      (snap, es) <-
        entries(user, Period(before, asked.to), currency, List(before, asked.from))
      recorded <- loader.recorded(snap, asked)
      largest  <- loader.largestExpense(snap, asked, currency)
    } yield Reports.recap(es, month, snap.categories, currency, recorded.values.sum, largest)
  }

}

object InsightService {

  export moneystack.model.budget.InsightApi.*

  val layer: URLayer[BudgetDataLoader, InsightService] = ZLayer.derive[InsightService]

}
