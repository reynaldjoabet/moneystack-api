package moneystack.model.budget

import java.time.LocalDate

import moneystack.model.money.{CurrencyCode, FxTable}
import moneystack.model.portfolio.{LiabilityId, UpcomingLoanPayment}
import moneystack.model.text.Title
import moneystack.model.Period
import cats.syntax.all.*

/**
  * An unpaid scheduled payment, in its account's currency.
  */
final case class CalendarPayment(
    recurringTransactionId: RecurringTransactionId,
    title: Title,
    budgetAccountId: BudgetAccountId,
    txKind: TransactionKind,
    due: LocalDate,
    amountMinor: Long,
    currency: CurrencyCode
)

/**
  * A payment due on one of the loans in the user's portfolio. A loan says nothing about the account
  * it is paid from, so it belongs to none.
  */
final case class CalendarLoanPayment(
    liabilityId: LiabilityId,
    title: Title,
    due: LocalDate,
    amountMinor: Long,
    currency: CurrencyCode
)

object CalendarLoanPayment {

  /**
    * The portfolio counts in whole units with decimals, the budget in hundredths.
    */
  def of(upcomingLoanPayment: UpcomingLoanPayment): CalendarLoanPayment =
    CalendarLoanPayment(
      upcomingLoanPayment.liabilityId,
      upcomingLoanPayment.name,
      upcomingLoanPayment.due,
      (upcomingLoanPayment.amount * 100).toLongExact,
      upcomingLoanPayment.currency
    )

}

/**
  * A day's recorded income and spending, what is planned for it, and the balance of all accounts as
  * it ends, less the loan payments due by then.
  */
final case class CalendarDay(
    date: LocalDate,
    incomeMinor: Long,
    expenseMinor: Long,
    transactions: Int,
    planned: List[CalendarPayment],
    balanceMinor: Long,
    loanPayments: List[CalendarLoanPayment] = Nil
)

/**
  * The first day a cash account is expected to end below zero, in its own currency, and the largest
  * payment that day.
  */
final case class LowBalance(
    budgetAccountId: BudgetAccountId,
    name: Title,
    currency: CurrencyCode,
    date: LocalDate,
    balanceMinor: Long,
    causedBy: Option[CalendarPayment]
)

/**
  * `expected...` add up the planned payments, and those of loans, in the period;
  * `closingBalanceMinor` is the balance as it ends.
  */
final case class BudgetCalendar(
    period: Period,
    currency: CurrencyCode,
    days: List[CalendarDay],
    lowBalances: List[LowBalance],
    expectedIncomeMinor: Long,
    expectedExpenseMinor: Long,
    closingBalanceMinor: Long
) derives CanEqual

object Calendars {

  /**
    * The longest calendar, in days.
    */
  val MaxDays = 366

  /**
    * An unpaid payment this many days late still counts as coming; an older one doesn't, as it was
    * likely paid elsewhere.
    */
  val OverdueDays = 30

  /**
    * Accounts that can't go below zero; credit cards and loans do so normally.
    */
  private val CashKinds =
    Set(BudgetAccountKind.Cash, BudgetAccountKind.Checking, BudgetAccountKind.Savings)

  /**
    * `movements` are what transactions moved in or out of each of `accounts` per day until the end
    * of `period`, where one day can stand for all before `period` and today. `recorded` counts the
    * transactions of each day. Planned payments change balances from tomorrow on: today's balance
    * is what the user has now, so a payment due today or overdue counts tomorrow.
    *
    * `loanPayments`, due from today on, count in the same way, but only for all accounts together:
    * nobody has said which one pays them, so none of them can cause a [[LowBalance]].
    */
  def build(
      budgetAccounts: List[BudgetAccount],
      movements: List[(BudgetAccountId, LocalDate, Long)],
      recurringTransactions: List[RecurringTransaction],
      entries: List[Entry],
      recorded: Map[LocalDate, Int],
      period: Period,
      today: LocalDate,
      fxTable: FxTable,
      currency: CurrencyCode,
      loanPayments: List[CalendarLoanPayment] = Nil
  ): Either[BudgetError, BudgetCalendar] = {
    val byId                    = budgetAccounts.map(a => a.id -> a).toMap
    val plannedCalendarPayments = recurringTransactions.flatMap(s =>
      byId
        .get(s.budgetAccountId)
        .toList
        .flatMap(budgetAccount =>
          Periods
            .occurrences(s, today.minusDays(OverdueDays.toLong), period.to)
            .map((_, due) =>
              CalendarPayment(
                s.id,
                s.title,
                s.budgetAccountId,
                s.txKind,
                due,
                s.amountMinor,
                budgetAccount.currency
              )
            )
        )
    )
    def signed(payment: CalendarPayment) =
      if (payment.txKind == TransactionKind.Income) payment.amountMinor else -payment.amountMinor
    val tomorrow                 = today.plusDays(1)
    def countsOn(due: LocalDate) = if (due.isAfter(today)) due else tomorrow
    val expected                 = plannedCalendarPayments.groupBy(payment => countsOn(payment.due))
    val changes                  =
      (movements ++ expected.toList.flatMap((day, xs) =>
        xs.map(payment => (payment.budgetAccountId, day, signed(payment)))
      ))
        .groupMapReduce(m => (m._1, m._2))(_._3)(_ + _)
    val changesOf = changes.toList.groupMap(_._1._1) { case ((_, day), delta) => day -> delta }

    /**
      * Each account's balance at the end of every day from `from` to the end of the period.
      */
    def balances(from: LocalDate): Map[BudgetAccountId, List[(LocalDate, Long)]] =
      budgetAccounts.map { budgetAccount =>
        val mine    = changesOf.getOrElse(budgetAccount.id, Nil).toMap
        val opening = budgetAccount.openingBalanceMinor + mine.collect {
          case (day, delta) if day.isBefore(from) => delta
        }.sum
        budgetAccount.id -> daysOf(Period(from, period.to))
          .scanLeft((from, opening)) { case ((_, b), day) => (day, b + mine.getOrElse(day, 0L)) }
          .drop(1)
      }.toMap

    val lows =
      if (period.to.isBefore(tomorrow)) Nil
      else {
        val ahead = balances(today)
        budgetAccounts
          .filter(a => CashKinds(a.kind))
          .flatMap { budgetAccount =>
            val days = ahead(budgetAccount.id)
            Option.when(days.headOption.exists(_._2 >= 0))(days.find(_._2 < 0)).flatten.map {
              (day, balance) =>
                val cause =
                  expected
                    .getOrElse(day, Nil)
                    .filter(payment =>
                      payment.budgetAccountId == budgetAccount.id && payment.txKind == TransactionKind.Expense
                    )
                    .maxByOption(_.amountMinor)
                LowBalance(
                  budgetAccount.id,
                  budgetAccount.name,
                  budgetAccount.currency,
                  day,
                  balance,
                  cause
                )
            }
          }
          .sortBy(_.date)
      }

    val inPeriod =
      plannedCalendarPayments.filter(payment => period.contains(payment.due)).groupBy(_.due)
    val loansInPeriod =
      loanPayments.filter(loanPayment => period.contains(loanPayment.due)).groupBy(_.due)
    val entriesOn        = entries.groupBy(_.date)
    val perBudgetAccount = balances(period.from)
    val byCurrency       = budgetAccounts.groupBy(_.currency)
    val loansByCurrency  = loanPayments.groupBy(_.currency)
    // What the loans have cost by the end of `day`
    def paidOnLoans(ofCurrency: CurrencyCode, day: LocalDate) =
      loansByCurrency
        .getOrElse(ofCurrency, Nil)
        .filterNot(loanPayment => countsOn(loanPayment.due).isAfter(day))
        .map(_.amountMinor)
        .sum
    // One sum per currency and day, so that each day is converted once per currency.
    val totals = (byCurrency.keySet ++ loansByCurrency.keySet).toList.map(ccy =>
      ccy -> byCurrency
        .getOrElse(ccy, Nil)
        .flatMap(a => perBudgetAccount(a.id))
        .groupMapReduce(_._1)(_._2)(_ + _)
    )
    for {
      days <- daysOf(period).traverse { day =>
                totals
                  .traverse((ccy, sums) =>
                    Reports.convert(
                      fxTable,
                      sums.getOrElse(day, 0L) - paidOnLoans(ccy, day),
                      ccy,
                      currency,
                      day
                    )
                  )
                  .map { ofDay =>
                    val dayEntries = entriesOn.getOrElse(day, Nil)
                    CalendarDay(
                      day,
                      dayEntries.filter(_.kind == CategoryKind.Income).map(_.amountMinor).sum,
                      dayEntries.filter(_.kind == CategoryKind.Expense).map(_.amountMinor).sum,
                      recorded.getOrElse(day, 0),
                      inPeriod
                        .getOrElse(day, Nil)
                        .sortBy(payment =>
                          (payment.title: String, payment.recurringTransactionId.value)
                        ),
                      ofDay.sum,
                      loansInPeriod.getOrElse(day, Nil)
                    )
                  }
              }
      converted <-
        inPeriod.values.flatten.toList.traverse(payment =>
          Reports
            .convert(fxTable, payment.amountMinor, payment.currency, currency, payment.due)
            .map(payment.txKind -> _)
        )
      convertedLoanPayments <-
        loansInPeriod.values.flatten.toList.traverse(loanPayment =>
          Reports.convert(
            fxTable,
            loanPayment.amountMinor,
            loanPayment.currency,
            currency,
            loanPayment.due
          )
        )
    } yield BudgetCalendar(
      period,
      currency,
      days,
      lows,
      converted.collect { case (TransactionKind.Income, a) => a }.sum,
      converted.collect { case (TransactionKind.Expense, a) => a }.sum + convertedLoanPayments.sum,
      days.lastOption.fold(0L)(_.balanceMinor)
    )
  }

  private def daysOf(period: Period): List[LocalDate] =
    Iterator.iterate(period.from)(_.plusDays(1)).takeWhile(!_.isAfter(period.to)).toList

}
