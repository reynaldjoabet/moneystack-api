package moneystack.service.budget

import java.time.{LocalDate, YearMonth}
import java.util.UUID

import zio.*

import moneystack.model.budget.*
import moneystack.model.error.BudgetError
import moneystack.model.money.CurrencyCode
import moneystack.model.Period
import resourceserver.model.jose.Subject
import cats.syntax.all.*
import BudgetChecks.check

/**
  * Analysis over the accounts a user can see: totals, category breakdowns, trends, period
  * comparison, cash flow, balances and their history, logging streaks and monthly recaps. Amounts
  * are in the requested currency. The reports are the shared pure functions in `Reports`; this
  * class loads what they read.
  */
final class InsightService(loader: BudgetDataLoader) {

  /**
    * What the user sees, with the entries of `period`, added up from each of `starts` until the
    * next.
    */
  private def entries(
      user: Subject,
      period: Period,
      currency: CurrencyCode,
      starts: List[LocalDate],
      budgetAccounts: Option[List[BudgetAccountId]] = None,
      tags: Boolean = false,
      categories: Boolean = true
  ): IO[BudgetError, (BudgetSnapshot, List[Entry])] =
    loader
      .loadSnapshot(user, List(currency), period, includeCategories = categories)
      .flatMap(budgetSnapshot =>
        loader
          .entries(
            budgetSnapshot,
            period,
            currency,
            EntryGroups(EntryDays.From(starts), tags, categories = categories),
            budgetAccounts
          )
          .map(budgetSnapshot -> _)
      )

  def summary(
      user: Subject,
      period: Period,
      currency: CurrencyCode,
      budgetAccounts: Option[List[BudgetAccountId]]
  ): IO[BudgetError, Summary] =
    for {
      budgetSnapshot           <- loader.loadSnapshot(user, List(currency), period, includeCategories = false)
      (foundEntries, recorded) <-
        loader.entries(
          budgetSnapshot,
          period,
          currency,
          EntryGroups(EntryDays.From(List(period.from)), categories = false),
          budgetAccounts
        ) <&> loader.transactionCounts(budgetSnapshot, period, budgetAccounts)
    } yield Reports.summary(foundEntries, period, currency, recorded.values.sum)

  def categories(
      user: Subject,
      period: Period,
      categoryKind: CategoryKind,
      currency: CurrencyCode,
      budgetAccounts: Option[List[BudgetAccountId]]
  ): IO[BudgetError, List[CategoryTotal]] =
    entries(user, period, currency, List(period.from), budgetAccounts).map(
      (budgetSnapshot, foundEntries) =>
        Reports.byCategory(foundEntries, period, categoryKind, budgetSnapshot.categories)
    )

  /**
    * A table of what is spent or earned by `lineDimension` and `columnDimension`.
    */
  def pivot(
      user: Subject,
      lineDimension: PivotDimension,
      columnDimension: PivotDimension,
      period: Period,
      categoryKind: CategoryKind,
      currency: CurrencyCode,
      budgetAccountIds: Option[List[BudgetAccountId]]
  ): IO[BudgetError, PivotTable] =
    for {
      _ <- check(
             lineDimension != columnDimension,
             BudgetError.Invalid("the lines and the columns must be different")
           )
      budgetSnapshot <- loader.loadSnapshot(user, List(currency), period)
      amounts         = (line: Option[PivotDimension], column: Option[PivotDimension]) =>
                  loader.pivotAmounts(
                    budgetSnapshot,
                    period,
                    categoryKind,
                    currency,
                    line,
                    column,
                    budgetAccountIds
                  )
      inside <- amounts(Some(lineDimension), Some(columnDimension))
      // Without tags all totals come from `inside`, which saves reading the same transactions again
      withoutTag = (pivotDimension: PivotDimension) =>
                     Option.when(pivotDimension != PivotDimension.Tag)(pivotDimension)
      countedOnce <- if (List(lineDimension, columnDimension).contains(PivotDimension.Tag))
                       amounts(withoutTag(lineDimension), withoutTag(columnDimension))
                     else ZIO.succeed(inside)
      ids = (pivotDimension: PivotDimension) =>
              (Option.when(lineDimension == pivotDimension)(inside.flatMap(_.lineKey)).toList ++
                Option
                  .when(columnDimension == pivotDimension)(inside.flatMap(_.columnKey))
                  .toList).flatten.distinct
                .map(UUID.fromString)
      names <- loader.namesOf(
                 budgetSnapshot,
                 ids(PivotDimension.Payee).map(PayeeId.assume(_)),
                 ids(PivotDimension.Tag).map(TagId.assume(_))
               )
      ownNames =
        budgetSnapshot.categories.map(c => c.id.value.toString -> (c.name: String)) ++
          budgetSnapshot.budgetAccounts.map(a => a.id.value.toString -> (a.name: String))
      pivotTable <- ZIO.fromEither(
                      Pivots.table(
                        lineDimension,
                        columnDimension,
                        period,
                        currency,
                        PivotAmounts(inside, countedOnce),
                        names ++ ownNames
                      )
                    )
    } yield pivotTable

  def trend(
      user: Subject,
      period: Period,
      bucket: Bucket,
      currency: CurrencyCode,
      budgetAccounts: Option[List[BudgetAccountId]]
  ): IO[BudgetError, List[TrendPoint]] = {
    // The first bucket can begin before the period
    val starts = Reports.trend(Nil, period, bucket).map(_.start).drop(1)
    entries(user, period, currency, period.from :: starts, budgetAccounts, categories = false)
      .map((_, found) => Reports.trend(found, period, bucket))
  }

  def compare(
      user: Subject,
      period: Period,
      currency: CurrencyCode
  ): IO[BudgetError, List[CategoryChange]] = {
    val before = Reports.previousPeriod(period).from
    entries(user, Period(before, period.to), currency, List(before, period.from))
      .map((budgetSnapshot, found) => Reports.compare(found, period, budgetSnapshot.categories))
  }

  def cashflow(
      user: Subject,
      period: Period,
      currency: CurrencyCode
  ): IO[BudgetError, List[FlowLink]] =
    entries(user, period, currency, List(period.from)).map((budgetSnapshot, foundEntries) =>
      Reports.cashflow(foundEntries, period, budgetSnapshot.categories)
    )

  def balances(
      user: Subject,
      asOf: LocalDate,
      currency: CurrencyCode
  ): IO[BudgetError, BudgetAccountBalances] =
    loader
      .loadSnapshot(user, List(currency), Period(asOf, asOf), includeCategories = false)
      .flatMap { budgetSnapshot =>
        loader.balanceChanges(budgetSnapshot.user, budgetSnapshot.budgetAccounts, asOf).flatMap {
          moved =>
            ZIO
              .fromEither(
                Reports
                  .balances(budgetSnapshot.budgetAccounts, moved, asOf, budgetSnapshot.fx, currency)
              )
              .map(found =>
                BudgetAccountBalances(asOf, currency, found, found.map(_.baseMinor).sum)
              )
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
    loader.loadSnapshot(user, List(currency), period, includeCategories = false).flatMap {
      budgetSnapshot =>
        val dates =
          (Iterator
            .iterate(YearMonth.from(period.from))(_.plusMonths(1))
            .takeWhile(!_.isAfter(YearMonth.from(period.to)))
            .map(_.atEndOfMonth)
            .filter(!_.isAfter(period.to))
            .toList :+ period.to).distinct
        loader
          .balanceChangesUntil(budgetSnapshot.user, budgetSnapshot.budgetAccounts, dates)
          .flatMap { moves =>
            val changes = moves
              .groupMap((_, date, _) => date)((budgetAccountId, _, delta) =>
                budgetAccountId -> delta
              )
            // What each account moved in all by each date
            val moved = dates
              .scanLeft(Map.empty[BudgetAccountId, Long])((so, date) =>
                so |+| changes.getOrElse(date, Nil).toMap
              )
              .drop(1)
            ZIO.fromEither(dates.zip(moved).traverse { (date, moved) =>
              Reports
                .balances(budgetSnapshot.budgetAccounts, moved, date, budgetSnapshot.fx, currency)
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
      ownedTags                      <- loader.tags(user)
      (budgetSnapshot, foundEntries) <-
        entries(user, period, currency, List(period.from), tags = true)
      movedEntries <-
        if (transfers) loader.taggedTransfers(budgetSnapshot, period, currency)
        else ZIO.succeed(Nil)
      chosenTags = if (tagIds.isEmpty) ownedTags else ownedTags.filter(t => tagIds.contains(t.id))
    } yield Reports.byTag(foundEntries ++ movedEntries, period, chosenTags)

  def recap(user: Subject, month: YearMonth, currency: CurrencyCode): IO[BudgetError, Recap] = {
    val before = month.minusMonths(1).atDay(1)
    val period = Period(month.atDay(1), month.atEndOfMonth)
    for {
      (budgetSnapshot, foundEntries) <-
        entries(user, Period(before, period.to), currency, List(before, period.from))
      recorded <- loader.transactionCounts(budgetSnapshot, period)
      largest  <- loader.largestExpense(budgetSnapshot, period, currency)
    } yield Reports.recap(
      foundEntries,
      month,
      budgetSnapshot.categories,
      currency,
      recorded.values.sum,
      largest
    )
  }

}

object InsightService {

  val layer: URLayer[BudgetDataLoader, InsightService] = ZLayer.derive[InsightService]

}
