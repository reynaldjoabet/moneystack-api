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
final class InsightService(loader: Loader) {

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
  ): IO[BudgetError, (Snapshot, List[Entry])] =
    loader
      .reference(user, List(currency))
      .flatMap(snap =>
        loader
          .entries(snap, period, currency, EntryGroups(EntryDays.From(starts), tags), wallets)
          .map(snap -> _)
      )

  def summary(
      user: Subject,
      period: Period,
      currency: CurrencyCode,
      wallets: Option[List[WalletId]]
  ): IO[BudgetError, Summary] =
    for {
      (snap, es) <- entries(user, period, currency, List(period.from), wallets)
      recorded   <- loader.recorded(snap, period, wallets)
    } yield Reports.summary(es, period, currency, recorded.values.sum)

  def categories(
      user: Subject,
      period: Period,
      kind: CategoryKind,
      currency: CurrencyCode,
      wallets: Option[List[WalletId]]
  ): IO[BudgetError, List[CategoryTotal]] =
    entries(user, period, currency, List(period.from), wallets).map((snap, es) =>
      Reports.byCategory(es, period, kind, snap.categories)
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
      .map((_, es) => Reports.trend(es, period, bucket))
  }

  def compare(
      user: Subject,
      period: Period,
      currency: CurrencyCode
  ): IO[BudgetError, List[CategoryChange]] = {
    val before = Reports.previousPeriod(period).from
    entries(user, Period(before, period.to), currency, List(before, period.from))
      .map((snap, es) => Reports.compare(es, period, snap.categories))
  }

  def cashflow(
      user: Subject,
      period: Period,
      currency: CurrencyCode
  ): IO[BudgetError, List[FlowLink]] =
    entries(user, period, currency, List(period.from)).map((snap, es) =>
      Reports.cashflow(es, period, snap.categories)
    )

  def balances(user: Subject, asOf: LocalDate, currency: CurrencyCode): IO[BudgetError, Balances] =
    loader.reference(user, List(currency)).flatMap { snap =>
      loader.moved(snap.wallets, asOf).flatMap { moved =>
        ZIO
          .fromEither(Reports.balances(snap.wallets, moved, asOf, snap.fx, currency))
          .map(bs => Balances(asOf, currency, bs, bs.map(_.baseMinor).sum))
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
    loader.reference(user, List(currency)).flatMap { snap =>
      val dates =
        (Iterator
          .iterate(YearMonth.from(period.from))(_.plusMonths(1))
          .takeWhile(!_.isAfter(YearMonth.from(period.to)))
          .map(_.atEndOfMonth)
          .filter(!_.isAfter(period.to))
          .toList :+ period.to).distinct
      loader.movedUntil(snap.wallets, dates).flatMap { moves =>
        val changes = moves.groupMap(_._2)((wallet, _, delta) => wallet -> delta)
        // What each wallet moved in all by each date
        val moved = dates
          .scanLeft(Map.empty[WalletId, Long])((so, date) =>
            so |+| changes.getOrElse(date, Nil).toMap
          )
          .drop(1)
        ZIO.fromEither(dates.zip(moved).traverse { (date, moved) =>
          Reports
            .balances(snap.wallets, moved, date, snap.fx, currency)
            .map(bs => date -> bs.map(_.baseMinor).sum)
        })
      }
    }

  def streak(user: Subject, today: LocalDate): UIO[Streak] =
    loader.loggedDays(user).map(Reports.streak(_, today))

  /**
    * Spending under each of `tags` (all of the user's when empty), as in [[Reports.byTag]]. With
    * `transfers`, tagged transfers count as spending too, such as money moved to savings.
    */
  def tags(
      user: Subject,
      period: Period,
      tags: List[TagId],
      currency: CurrencyCode,
      transfers: Boolean
  ): IO[BudgetError, List[TagTotal]] =
    for {
      owned      <- loader.tags(user)
      (snap, es) <- entries(user, period, currency, List(period.from), tags = true)
      moved      <- if (transfers) loader.taggedTransfers(snap, period, currency) else ZIO.succeed(Nil)
      chosen      = if (tags.isEmpty) owned else owned.filter(t => tags.contains(t.id))
    } yield Reports.byTag(es ++ moved, period, chosen)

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

  val layer: URLayer[Loader, InsightService] = ZLayer.derive[InsightService]

}
