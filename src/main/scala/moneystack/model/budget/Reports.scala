package moneystack.model.budget

import java.time.{DayOfWeek, LocalDate, YearMonth}
import java.time.temporal.{ChronoUnit, TemporalAdjusters}

import scala.math.BigDecimal.RoundingMode

import moneystack.model.error.BudgetError
import moneystack.model.money.{CurrencyCode, FxTable}
import moneystack.model.Period
import cats.syntax.all.*

object Reports {

  private def pct(part: BigDecimal, whole: BigDecimal): BigDecimal =
    if (whole == 0) BigDecimal(0) else (part / whole * 100).setScale(2, RoundingMode.HALF_EVEN)

  /**
    * As every converted amount is rounded.
    */
  private[budget] def rounded(x: BigDecimal): BigDecimal = x.setScale(0, RoundingMode.HALF_EVEN)

  private def minor(x: BigDecimal): Long = rounded(x).toLong

  /**
    * Converts minor units between currencies on a date.
    */
  def convert(
      fxTable: FxTable,
      amountMinor: Long,
      fromCurrency: CurrencyCode,
      toCurrency: CurrencyCode,
      date: LocalDate
  ): Either[BudgetError, Long] =
    fxTable
      .convertOpt(BigDecimal(amountMinor), fromCurrency, toCurrency, date)
      .map(minor)
      .toRight(BudgetError.MissingFxRate(fromCurrency, toCurrency))

  private def within(entries: List[Entry], period: Period) =
    entries.filter(e => period.contains(e.date))

  /**
    * @param transactions
    *   how many are behind the entries of `period`
    */
  def summary(
      entries: List[Entry],
      period: Period,
      currency: CurrencyCode,
      transactions: Int
  ): Summary = {
    val periodEntries = within(entries, period)
    val income        = periodEntries.filter(_.kind == CategoryKind.Income).map(_.amountMinor).sum
    val expense       = periodEntries.filter(_.kind == CategoryKind.Expense).map(_.amountMinor).sum
    Summary(
      period.from,
      period.to,
      currency,
      income,
      expense,
      income - expense,
      Option.when(income > 0)(pct(BigDecimal(income - expense), BigDecimal(income))),
      minor(BigDecimal(expense) / period.days),
      transactions
    )
  }

  /**
    * Totals per top-level category (subcategories roll up and are listed beneath).
    */
  def byCategory(
      entries: List[Entry],
      period: Period,
      categoryKind: CategoryKind,
      categories: List[Category]
  ): List[CategoryTotal] = {
    val categoriesById                       = categories.map(c => c.id -> c).toMap
    val periodEntries                        = within(entries, period).filter(_.kind == categoryKind)
    val total                                = BigDecimal(periodEntries.map(_.amountMinor).sum)
    def name(categoryId: Option[CategoryId]) =
      categoryId.flatMap(categoriesById.get).fold("Uncategorized")(_.name)
    def top(categoryId: Option[CategoryId]) =
      categoryId.flatMap(categoriesById.get).fold(categoryId)(c => c.parentId.orElse(Some(c.id)))
    periodEntries
      .groupBy(e => top(e.categoryId))
      .toList
      .map { case (parentCategoryId, entries) =>
        val subcategories = entries
          .filter(r => r.categoryId != parentCategoryId)
          .groupBy(_.categoryId)
          .toList
          .map { case (sub, subRows) =>
            val amount = subRows.map(_.amountMinor).sum
            CategoryTotal(sub, name(sub), amount, pct(BigDecimal(amount), total), Nil)
          }
          .sortBy(-_.amountMinor)
        val amount = entries.map(_.amountMinor).sum
        CategoryTotal(
          parentCategoryId,
          name(parentCategoryId),
          amount,
          pct(BigDecimal(amount), total),
          subcategories
        )
      }
      .sortBy(-_.amountMinor)
  }

  def bucketStart(date: LocalDate, bucket: Bucket): LocalDate = bucket match {
    case Bucket.Day   => date
    case Bucket.Week  => date.`with`(TemporalAdjusters.previousOrSame(DayOfWeek.MONDAY))
    case Bucket.Month => date.withDayOfMonth(1)
  }

  /**
    * Income and spending per bucket, including empty buckets.
    */
  def trend(entries: List[Entry], period: Period, bucket: Bucket): List[TrendPoint] = {
    val step = bucket match {
      case Bucket.Day   => ChronoUnit.DAYS; case Bucket.Week => ChronoUnit.WEEKS;
      case Bucket.Month => ChronoUnit.MONTHS
    }
    val starts =
      Iterator
        .iterate(bucketStart(period.from, bucket))(_.plus(1, step))
        .takeWhile(!_.isAfter(period.to))
        .toList
    val grouped = within(entries, period).groupBy(e => bucketStart(e.date, bucket))
    starts.map { s =>
      val entries = grouped.getOrElse(s, Nil)
      val income  = entries.filter(_.kind == CategoryKind.Income).map(_.amountMinor).sum
      val expense = entries.filter(_.kind == CategoryKind.Expense).map(_.amountMinor).sum
      TrendPoint(s, income, expense, income - expense)
    }
  }

  /**
    * The same-length period immediately before `period`.
    */
  def previousPeriod(period: Period): Period =
    Period(period.from.minusDays(period.days), period.from.minusDays(1))

  /**
    * Spending per top-level category against the previous period, biggest increase first.
    */
  def compare(
      entries: List[Entry],
      period: Period,
      categories: List[Category]
  ): List[CategoryChange] = {
    val currentByCategory = byCategory(entries, period, CategoryKind.Expense, categories)
      .map(c => c.categoryId -> c)
      .toMap
    val previousByCategory =
      byCategory(entries, previousPeriod(period), CategoryKind.Expense, categories)
        .map(c => c.categoryId -> c)
        .toMap
    (currentByCategory.keySet ++ previousByCategory.keySet).toList
      .map { categoryId =>
        val currentAmountMinor  = currentByCategory.get(categoryId).fold(0L)(_.amountMinor)
        val previousAmountMinor = previousByCategory.get(categoryId).fold(0L)(_.amountMinor)
        CategoryChange(
          categoryId,
          currentByCategory
            .get(categoryId)
            .orElse(previousByCategory.get(categoryId))
            .fold("Uncategorized")(_.name),
          currentAmountMinor,
          previousAmountMinor,
          currentAmountMinor - previousAmountMinor,
          Option.when(previousAmountMinor != 0)(
            pct(
              BigDecimal(currentAmountMinor - previousAmountMinor),
              BigDecimal(previousAmountMinor)
            )
          )
        )
      }
      .sortBy(c => -c.changeMinor)
  }

  /**
    * Money flow for a Sankey chart: income categories into "Income", out to spending categories and
    * savings.
    */
  def cashflow(entries: List[Entry], period: Period, categories: List[Category]): List[FlowLink] = {
    val incomeCategoryTotals  = byCategory(entries, period, CategoryKind.Income, categories)
    val expenseCategoryTotals = byCategory(entries, period, CategoryKind.Expense, categories)
    val incomeMinor           = incomeCategoryTotals.map(_.amountMinor).sum
    val expensesMinor         = expenseCategoryTotals.map(_.amountMinor).sum
    incomeCategoryTotals
      .filter(_.amountMinor > 0)
      .map(c => FlowLink(c.name, "Income", c.amountMinor)) ++
      Option
        .when(expensesMinor > incomeMinor)(
          FlowLink("Deficit", "Income", expensesMinor - incomeMinor)
        )
        .toList ++
      expenseCategoryTotals
        .filter(_.amountMinor > 0)
        .map(c => FlowLink("Income", c.name, c.amountMinor)) ++
      Option
        .when(incomeMinor > expensesMinor)(
          FlowLink("Income", "Savings", incomeMinor - expensesMinor)
        )
        .toList
  }

  /**
    * Signed effect of a transaction on each account it touches, in the account's own currency.
    */
  def effects(transaction: Transaction): List[(BudgetAccountId, Long)] = transaction.kind match {
    case TransactionKind.Income   => List(transaction.budgetAccountId -> transaction.amountMinor)
    case TransactionKind.Expense  => List(transaction.budgetAccountId -> -transaction.amountMinor)
    case TransactionKind.Transfer =>
      (transaction.budgetAccountId -> -transaction.amountMinor) :: transaction.toBudgetAccountId
        .map(_ -> transaction.toAmountMinor.getOrElse(transaction.amountMinor))
        .toList
  }

  def balances(
      budgetAccounts: List[BudgetAccount],
      transactions: List[Transaction],
      asOf: LocalDate,
      fxTable: FxTable,
      currency: CurrencyCode
  ): Either[BudgetError, List[BudgetAccountBalance]] =
    balances(
      budgetAccounts,
      transactions
        .filter(!_.date.isAfter(asOf))
        .flatMap(effects)
        .groupMapReduce((budgetAccountId, _) => budgetAccountId)((_, deltaMinor) => deltaMinor)(
          _ + _
        ),
      asOf,
      fxTable,
      currency
    )

  /**
    * Balances from what has already `moved` in or out of each account.
    */
  def balances(
      budgetAccounts: List[BudgetAccount],
      moved: Map[BudgetAccountId, Long],
      asOf: LocalDate,
      fxTable: FxTable,
      currency: CurrencyCode
  ): Either[BudgetError, List[BudgetAccountBalance]] =
    budgetAccounts
      .foldLeft[Either[BudgetError, List[BudgetAccountBalance]]](Right(Nil)) {
        (acc, budgetAccount) =>
          val native = budgetAccount.openingBalanceMinor + moved.getOrElse(budgetAccount.id, 0L)
          acc.flatMap(l =>
            convert(fxTable, native, budgetAccount.currency, currency, asOf)
              .map(b =>
                BudgetAccountBalance(
                  budgetAccount.id,
                  budgetAccount.name,
                  budgetAccount.kind,
                  budgetAccount.currency,
                  native,
                  b
                ) :: l
              )
          )
      }
      .map(_.reverse)

  /**
    * Consecutive days with at least one transaction, counting back from today (or yesterday if
    * nothing yet today).
    */
  def streak(dates: Set[LocalDate], today: LocalDate): Streak = {
    val streakEndDate         = if (dates(today)) today else today.minusDays(1)
    val currentStreak         = Iterator.iterate(streakEndDate)(_.minusDays(1)).takeWhile(dates).size
    val (longestStreak, _, _) = dates.toList.sorted
      .foldLeft((0, 0, Option.empty[LocalDate])) {
        case ((longestSoFar, streakLength, previousDate), date) =>
          val length = if (previousDate.contains(date.minusDays(1))) streakLength + 1 else 1
          (longestSoFar.max(length), length, Some(date))
      }
    Streak(currentStreak, longestStreak, dates(today))
  }

  def recap(
      entries: List[Entry],
      month: YearMonth,
      categories: List[Category],
      currency: CurrencyCode,
      transactions: Int,
      largest: Option[TransactionId]
  ): Recap = {
    val period        = Period(month.atDay(1), month.atEndOfMonth)
    val previousMonth = Period(month.minusMonths(1).atDay(1), month.minusMonths(1).atEndOfMonth)
    val summed        = summary(entries, period, currency, transactions)
    val prevExpense   =
      within(entries, previousMonth).filter(_.kind == CategoryKind.Expense).map(_.amountMinor).sum
    Recap(
      month,
      summed,
      byCategory(entries, period, CategoryKind.Expense, categories).take(3),
      largest,
      prevExpense,
      Option.when(prevExpense != 0)(
        pct(BigDecimal(summed.expenseMinor - prevExpense), BigDecimal(prevExpense))
      )
    )
  }

  // ---- budgets ----

  /**
    * A category filter covers its subcategories too.
    */
  private def withSubcategories(
      categoryIds: List[CategoryId],
      categories: List[Category]
  ): Set[CategoryId] =
    categoryIds.toSet ++ categories.filter(c => c.parentId.exists(categoryIds.contains)).map(_.id)

  /**
    * Whether `budget` counts `entry` on whatever day it falls; `included`/`excluded` are its
    * expanded category filters.
    */
  private def covers(
      budget: Budget,
      entry: Entry,
      included: Set[CategoryId],
      excluded: Set[CategoryId]
  ): Boolean =
    entry.kind == (if (budget.income) CategoryKind.Income else CategoryKind.Expense) &&
      !entry.excludedBudgets.contains(budget.id) &&
      (budget.budgetAccountIds.isEmpty || budget.budgetAccountIds.contains(
        entry.budgetAccountId
      )) &&
      (budget.categoryIds.isEmpty || entry.categoryId.exists(included.contains)) &&
      !entry.categoryId.exists(excluded.contains)

  /**
    * Entries a budget counts in `period` (already in the budget's currency).
    */
  def counted(
      budget: Budget,
      entries: List[Entry],
      period: Period,
      categories: List[Category]
  ): List[Entry] = {
    val included = withSubcategories(budget.categoryIds, categories)
    val excluded = withSubcategories(budget.excludedCategoryIds, categories)
    within(entries, period).filter(covers(budget, _, included, excluded))
  }

  /**
    * Spending in `period` that none of `budgets` counts, by category: what has no budget yet. A
    * budget covers only the days it runs; income budgets and archived ones cover nothing.
    */
  def unbudgeted(
      budgets: List[Budget],
      entries: List[Entry],
      period: Period,
      categories: List[Category]
  ): List[CategoryTotal] =
    byCategory(
      unbudgetedEntries(budgets, entries, period, categories),
      period,
      CategoryKind.Expense,
      categories
    )

  /**
    * The entries behind [[unbudgeted]].
    */
  def unbudgetedEntries(
      budgets: List[Budget],
      entries: List[Entry],
      period: Period,
      categories: List[Category]
  ): List[Entry] = {
    val spending = budgets
      .filter(b => !b.income && !b.archived)
      .map(b =>
        (
          b,
          withSubcategories(b.categoryIds, categories),
          withSubcategories(b.excludedCategoryIds, categories)
        )
      )
    within(entries, period).filter(e =>
      e.kind == CategoryKind.Expense &&
        !spending.exists { case (b, includedCategoryIds, excludedCategoryIds) =>
          Periods.periodOf(b, e.date).isDefined && covers(
            b,
            e,
            includedCategoryIds,
            excludedCategoryIds
          )
        }
    )
  }

  /**
    * The budget's period containing `asOf`. `marks` are what the user set on its periods, by first
    * day: a reset period starts without the previous one's rollover. `entries` must cover up to 3
    * periods before for the pace, and `planned` holds the budget's scheduled payments in the period
    * (see [[planned]]).
    */
  def status(
      budget: Budget,
      entries: List[Entry],
      categories: List[Category],
      asOf: LocalDate,
      marks: Map[LocalDate, BudgetPeriodMark] = Map.empty,
      planned: List[ScheduledBill] = Nil
  ): Option[BudgetStatus] =
    Periods.periodOf(budget, asOf).map { p =>
      val mark     = marks.get(p.from)
      val reset    = mark.exists(_.rolloverReset)
      val spent    = counted(budget, entries, p, categories).map(_.amountMinor).sum
      val rollover =
        if (!budget.rollover || reset) 0L
        else
          Periods
            .previous(budget, p)
            .fold(0L)(previousPeriod =>
              (budget.amountMinor - counted(budget, entries, previousPeriod, categories)
                .map(_.amountMinor)
                .sum).max(0L)
            )
      val available          = budget.amountMinor + rollover
      val remaining          = available - spent
      val elapsed            = ChronoUnit.DAYS.between(p.from, asOf) + 1
      val daysLeft           = p.days - elapsed + 1
      val categoriesById     = categories.map(c => c.id -> c).toMap
      val spendingByCategory =
        counted(budget, entries, p, categories)
          .flatMap(e =>
            e.categoryId
              .map(id => categoriesById.get(id).flatMap(_.parentId).getOrElse(id) -> e.amountMinor)
          )
          .groupMapReduce((categoryId, _) => categoryId)((_, amountMinor) => amountMinor)(_ + _)
      val limits             = budget.categoryLimits.map(l => l.categoryId -> l.amountMinor).toMap
      val (bills, uncovered) = coverage(planned.filter(x => p.contains(x.due)), remaining)
      val categoryRows       = (spendingByCategory.keySet ++ limits.keySet).toList
        .map { id =>
          LimitStatus(
            id,
            categoriesById.get(id).fold("Uncategorized")(_.name),
            limits.get(id),
            spendingByCategory.getOrElse(id, 0L)
          )
        }
        .sortBy(-_.spentMinor)
      BudgetStatus(
        budget.id,
        budget.name,
        p,
        budget.currency,
        budget.amountMinor,
        rollover,
        available,
        spent,
        remaining,
        pct(BigDecimal(spent), BigDecimal(available)),
        daysLeft,
        if (daysLeft > 0) (remaining.max(0L)) / daysLeft else 0L,
        minor(BigDecimal(spent) / elapsed * p.days),
        spent > available,
        categoryRows,
        mark.flatMap(_.note),
        reset,
        pace(budget, entries, categories, p, asOf, available, spent, planned),
        bills,
        uncovered
      )
    }

  /**
    * Marks which unpaid bills `remaining` still pays for, earliest first, and how much is missing
    * for the rest.
    */
  private def coverage(
      planned: List[ScheduledBill],
      remaining: Long
  ): (List[ScheduledBill], Long) = {
    val left            = remaining.max(0L)
    val (owed, checked) =
      planned.sortBy(x => (x.due, x.title: String)).foldLeft((0L, List.empty[ScheduledBill])) {
        case ((sum, scheduledBills), x) =>
          if (x.paid) (sum, x.copy(covered = true) :: scheduledBills)
          else
            (sum + x.amountMinor, x.copy(covered = sum + x.amountMinor <= left) :: scheduledBills)
      }
    (checked.reverse, (owed - left).max(0L))
  }

  /**
    * How many of the period's days have passed, today included, as a share of all of them.
    */
  private def elapsedShare(period: Period, asOf: LocalDate): BigDecimal =
    BigDecimal(
      (ChronoUnit.DAYS.between(period.from, asOf) + 1).max(0L).min(period.days)
    ) / period.days

  /**
    * Past periods whose spending can set the usual pace.
    */
  val PaceHistory = 3

  /**
    * See [[Pace]]. Only for the period containing `asOf`, with something available to spend.
    */
  def pace(
      budget: Budget,
      entries: List[Entry],
      categories: List[Category],
      period: Period,
      asOf: LocalDate,
      available: Long,
      spent: Long,
      planned: List[ScheduledBill] = Nil
  ): Option[Pace] =
    Option.when(period.contains(asOf) && available > 0) {
      val share   = elapsedShare(period, asOf)
      val earlier = Iterator
        .iterate(Periods.previous(budget, period))(_.flatMap(Periods.previous(budget, _)))
        .takeWhile(_.isDefined)
        .flatten
        .take(PaceHistory)
        .toList
      val shares = earlier.flatMap { q =>
        val countedEntries = counted(budget, entries, q, categories)
        val total          = countedEntries.map(_.amountMinor).sum
        Option.when(total > 0) {
          // The same share of q's days; the small epsilon keeps rounding from counting a whole extra day.
          val throughDay =
            (share * q.days - BigDecimal("1e-9")).setScale(0, RoundingMode.CEILING).toLong
          val byThen = countedEntries
            .filter(e => ChronoUnit.DAYS.between(q.from, e.date) < throughDay)
            .map(_.amountMinor)
            .sum
          (BigDecimal(byThen) / total).max(0).min(1)
        }
      }
      val inPeriod           = planned.filter(x => period.contains(x.due))
      val plannedTotal       = inPeriod.map(_.amountMinor).sum
      val (source, expected) =
        if (shares.size >= 2) ("history", median(shares))
        else if (plannedTotal > 0) {
          val dueByNow = inPeriod.filter(!_.due.isAfter(asOf)).map(_.amountMinor).sum
          val rest     = BigDecimal((available - plannedTotal).max(0L)) * share
          ("schedule", ((BigDecimal(dueByNow) + rest) / available).min(1))
        } else ("even", share)
      val expectedMinor = minor(expected * available)
      Pace(
        source,
        (expected * 100).setScale(2, RoundingMode.HALF_EVEN),
        expectedMinor,
        (spent - expectedMinor).max(0L),
        spent > expectedMinor
      )
    }

  private def median(values: List[BigDecimal]): BigDecimal = {
    val sorted = values.sorted
    if (sorted.size % 2 == 1) sorted(sorted.size / 2)
    else (sorted(sorted.size / 2 - 1) + sorted(sorted.size / 2)) / 2
  }

  /**
    * `budget`'s scheduled payments due in `period`, in its currency, by due date: the recurring
    * transactions of its kind on its accounts and categories. A paid occurrence (in `paid`, by
    * recurring transaction and due date) counts even if the recurring transaction has since been
    * paused; an unpaid one only while it is active and not yet passed over; a skipped one not at
    * all.
    */
  def planned(
      budget: Budget,
      recurringTransactions: List[RecurringTransaction],
      paid: Set[(RecurringTransactionId, LocalDate)],
      period: Period,
      categories: List[Category],
      budgetAccounts: Map[BudgetAccountId, BudgetAccount],
      fxTable: FxTable
  ): Either[BudgetError, List[ScheduledBill]] = {
    val transactionKind          = if (budget.income) TransactionKind.Income else TransactionKind.Expense
    val included                 = withSubcategories(budget.categoryIds, categories)
    val excluded                 = withSubcategories(budget.excludedCategoryIds, categories)
    val ownRecurringTransactions = recurringTransactions.filter { s =>
      s.txKind == transactionKind &&
      (budget.budgetAccountIds.isEmpty || budget.budgetAccountIds.contains(s.budgetAccountId)) &&
      (budget.categoryIds.isEmpty || s.categoryId.exists(included.contains)) &&
      !s.categoryId.exists(excluded.contains)
    }
    ownRecurringTransactions
      .flatTraverse { s =>
        val ccy = budgetAccounts.get(s.budgetAccountId).fold(budget.currency)(_.currency)
        Iterator
          .from(0)
          .map(n => n -> Periods.due(s, n))
          .takeWhile { case (_, d) => d.exists(!_.isAfter(period.to)) }
          .collect {
            case (n, Some(d))
                if period.contains(d) && (paid((s.id, d)) || (s.active && n >= s.nextIndex)) =>
              d
          }
          .toList
          .traverse(d =>
            convert(fxTable, s.amountMinor, ccy, budget.currency, d)
              .map(a => ScheduledBill(s.id, s.title, d, a, paid((s.id, d)), covered = false))
          )
      }
      .map(_.sortBy(_.due))
  }

  /**
    * Spending in `period` under each of `tags`, as a share of those tags' spending and of income. A
    * refund lowers its tag's total; a transaction tagged with several of `tags` counts under each.
    */
  def byTag(entries: List[Entry], period: Period, tags: List[Tag]): List[TagTotal] = {
    val periodEntries   = within(entries, period)
    val income          = periodEntries.filter(_.kind == CategoryKind.Income).map(_.amountMinor).sum
    val spendingEntries = periodEntries.filter(_.kind == CategoryKind.Expense)
    val spendingByTag   =
      tags.map(tag => tag -> spendingEntries.filter(_.tags.contains(tag.id)).map(_.amountMinor).sum)
    val totalTaggedSpending = spendingByTag.map((_, amountMinor) => amountMinor).sum
    spendingByTag
      .map { case (tag, amountMinor) =>
        val ofIncome = Option.when(income > 0)(pct(BigDecimal(amountMinor), BigDecimal(income)))
        TagTotal(
          tag.id,
          tag.name,
          amountMinor,
          pct(BigDecimal(amountMinor), BigDecimal(totalTaggedSpending)),
          ofIncome,
          tag.targetPct,
          (ofIncome, tag.targetPct).mapN(_ > _)
        )
      }
      .sortBy(-_.amountMinor)
  }

  /**
    * Spending in up to `periods` periods before the one containing `asOf`.
    */
  def averages(
      budget: Budget,
      entries: List[Entry],
      categories: List[Category],
      asOf: LocalDate,
      periods: Int
  ): BudgetAverages = {
    val previousPeriodSpending = history(budget, entries, categories, asOf, periods + 1)
      .drop(1)
      .map((_, amountMinor) => amountMinor)
    BudgetAverages(
      budget.id,
      budget.amountMinor,
      previousPeriodSpending.size,
      previousPeriodSpending.headOption,
      Option.when(previousPeriodSpending.nonEmpty)(
        minor(BigDecimal(previousPeriodSpending.sum) / previousPeriodSpending.size)
      )
    )
  }

  /**
    * Past periods (most recent first) with what was counted in each, for history charts.
    */
  def history(
      budget: Budget,
      entries: List[Entry],
      categories: List[Category],
      asOf: LocalDate,
      periods: Int
  ): List[(Period, Long)] =
    Iterator
      .iterate(Periods.periodOf(budget, asOf))(_.flatMap(Periods.previous(budget, _)))
      .takeWhile(_.isDefined)
      .take(periods)
      .flatten
      .map(p => p -> counted(budget, entries, p, categories).map(_.amountMinor).sum)
      .toList

  // ---- objectives ----

  /**
    * `linked` are the sums of the objective's transactions, already in its currency, and
    * `transactions` how many there are.
    */
  def objective(
      objective: Objective,
      linked: List[(TransactionKind, Long)],
      transactions: Int
  ): ObjectiveProgress = {
    val incoming = linked.collect { case (TransactionKind.Income, a) => a }.sum
    val outgoing = linked.collect { case (TransactionKind.Expense | TransactionKind.Transfer, a) =>
      a
    }.sum
    val (principal, repaid, amount) = objective.kind match {
      case ObjectiveKind.Goal     => (outgoing, incoming, outgoing - incoming)
      case ObjectiveKind.Lent     => (outgoing, incoming, outgoing - incoming)
      case ObjectiveKind.Borrowed => (incoming, outgoing, incoming - outgoing)
    }
    val (remaining, done) = objective.kind match {
      case ObjectiveKind.Goal =>
        (
          (objective.targetMinor - amount).max(0L),
          pct(BigDecimal(amount), BigDecimal(objective.targetMinor))
        )
      case _ => (amount.max(0L), pct(BigDecimal(repaid), BigDecimal(principal)))
    }
    ObjectiveProgress(objective, principal, repaid, amount, remaining, done.min(100), transactions)
  }

}
