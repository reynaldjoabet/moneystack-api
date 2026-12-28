package moneystack.model.budget

import java.time.temporal.{ChronoUnit, TemporalAdjusters}
import java.time.LocalDate

/**
  * An inclusive date range.
  */
final case class Period(from: LocalDate, to: LocalDate) {

  def contains(date: LocalDate): Boolean = !date.isBefore(from) && !date.isAfter(to)
  def days: Long                         = ChronoUnit.DAYS.between(from, to) + 1

}

object Periods {

  private def unit(recurrence: Recurrence): ChronoUnit = recurrence match {
    case Recurrence.Daily   => ChronoUnit.DAYS
    case Recurrence.Weekly  => ChronoUnit.WEEKS
    case Recurrence.Monthly => ChronoUnit.MONTHS
    case Recurrence.Yearly  => ChronoUnit.YEARS
    case Recurrence.Custom  => ChronoUnit.FOREVER
  }

  /**
    * Start of the k-th period (from the anchor, not cumulative, so month-end anchors don't drift).
    */
  private def startOf(budget: Budget, index: Long): LocalDate =
    budget.startDate.plus(index * budget.periodLength, unit(budget.recurrence))

  /**
    * The budget period containing `date`, if the budget is running then.
    */
  def periodOf(budget: Budget, date: LocalDate): Option[Period] =
    budget.recurrence match {
      case Recurrence.Custom =>
        budget.endDate.map(Period(budget.startDate, _)).filter(_.contains(date))
      case r =>
        if (date.isBefore(budget.startDate)) None
        else {
          // `between` truncates on calendar units (Jan 31 -> Feb 28 is "0 months"), so estimate, then adjust.
          var k = unit(r).between(budget.startDate, date) / budget.periodLength
          while (!startOf(budget, k + 1).isAfter(date)) k     += 1
          while (k > 0 && startOf(budget, k).isAfter(date)) k -= 1
          val period = Period(startOf(budget, k), startOf(budget, k + 1).minusDays(1))
          Option.when(budget.endDate.forall(!period.from.isAfter(_)))(
            period.copy(to =
              budget.endDate.fold(period.to)(e => if (e.isBefore(period.to)) e else period.to)
            )
          )
        }
    }

  /**
    * The period before `period`, for rollover and comparisons.
    */
  def previous(budget: Budget, period: Period): Option[Period] =
    periodOf(budget, period.from.minusDays(1))

  // ---- recurring transactions ----

  def stepUnit(frequency: Frequency): ChronoUnit = frequency match {
    case Frequency.Daily   => ChronoUnit.DAYS
    case Frequency.Weekly  => ChronoUnit.WEEKS
    case Frequency.Monthly => ChronoUnit.MONTHS
    case Frequency.Yearly  => ChronoUnit.YEARS
  }

  private def regularDate(recurringTransaction: RecurringTransaction, index: Int): LocalDate = {
    val date =
      recurringTransaction.startDate.plus(
        index.toLong * recurringTransaction.interval,
        stepUnit(recurringTransaction.frequency)
      )
    if (recurringTransaction.lastDayOfMonth) date.`with`(TemporalAdjusters.lastDayOfMonth())
    else date
  }

  /**
    * The date the recurring transaction gives occurrence `index`, if it still runs then. It
    * identifies the occurrence, moved or not.
    */
  def scheduled(recurringTransaction: RecurringTransaction, index: Int): Option[LocalDate] =
    Option
      .when(index >= 0 && recurringTransaction.maxOccurrences.forall(index < _))(
        regularDate(recurringTransaction, index)
      )
      .filter(d => recurringTransaction.endDate.forall(!d.isAfter(_)))

  /**
    * Whether the next occurrence can move to `date`: after the occurrence before it, before the one
    * after it.
    */
  def canMoveTo(recurringTransaction: RecurringTransaction, date: LocalDate): Boolean =
    scheduled(recurringTransaction, recurringTransaction.nextIndex).isDefined && date.isBefore(
      regularDate(recurringTransaction, recurringTransaction.nextIndex + 1)
    ) &&
      (recurringTransaction.nextIndex == 0 || date.isAfter(
        regularDate(recurringTransaction, recurringTransaction.nextIndex - 1)
      ))

  /**
    * Due date of occurrence `index`, if the recurring transaction still runs then: its scheduled
    * date, or the day it was moved to.
    */
  def due(recurringTransaction: RecurringTransaction, index: Int): Option[LocalDate] =
    scheduled(recurringTransaction, index).map(d =>
      recurringTransaction.movedTo
        .filter(m => index == recurringTransaction.nextIndex && canMoveTo(recurringTransaction, m))
        .getOrElse(d)
    )

  def nextDue(recurringTransaction: RecurringTransaction): Option[LocalDate] =
    if (recurringTransaction.active) due(recurringTransaction, recurringTransaction.nextIndex)
    else None

  /**
    * Unpaid occurrences due in `[from, to]`, with their indices.
    */
  def occurrences(
      recurringTransaction: RecurringTransaction,
      from: LocalDate,
      to: LocalDate
  ): List[(Int, LocalDate)] =
    if (!recurringTransaction.active) Nil
    else
      Iterator
        .from(recurringTransaction.nextIndex)
        .map(n => n -> due(recurringTransaction, n))
        .takeWhile { case (_, d) => d.exists(!_.isAfter(to)) }
        .collect { case (n, Some(d)) if !d.isBefore(from) => n -> d }
        .toList

  /**
    * Monthly-equivalent cost, for comparing subscriptions billed at different frequencies.
    */
  def monthlyCost(recurringTransaction: RecurringTransaction): BigDecimal = {
    val perUnit = recurringTransaction.frequency match {
      case Frequency.Daily   => BigDecimal(365) / 12
      case Frequency.Weekly  => BigDecimal(52) / 12
      case Frequency.Monthly => BigDecimal(1)
      case Frequency.Yearly  => BigDecimal(1) / 12
    }
    (BigDecimal(recurringTransaction.amountMinor) * perUnit / recurringTransaction.interval)
      .setScale(0, BigDecimal.RoundingMode.HALF_EVEN)
  }

}
