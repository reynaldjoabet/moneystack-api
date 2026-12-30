package moneystack.model.portfolio

import java.time.{LocalDate, YearMonth}
import java.time.temporal.ChronoUnit

import scala.math.BigDecimal.RoundingMode

/**
  * Daily compounding over actual calendar days, contributions at the end of each month; optimistic
  * and pessimistic scenarios are the expected return plus and minus two points (pessimistic never
  * below zero).
  */
object SaveUp {

  val MaxMonths = 1200

  private def money(x: BigDecimal) = x.setScale(2, RoundingMode.HALF_EVEN)

  /**
    * End-of-month dates from `asOf`, `months` of them.
    */
  private def monthEnds(asOf: LocalDate, months: Int): List[LocalDate] = (1 to months).toList
    .map(i => YearMonth.from(asOf).plusMonths(i.toLong - 1).atEndOfMonth)
    .map(d => if (d.isBefore(asOf)) asOf else d)

  /**
    * Balance at each month end.
    */
  def path(
      current: BigDecimal,
      monthly: BigDecimal,
      annualReturn: BigDecimal,
      asOf: LocalDate,
      months: Int
  ): List[BigDecimal] = {
    val daily = annualReturn.toDouble / 365.0
    monthEnds(asOf, months)
      .scanLeft((asOf, current.toDouble)) { case ((prev, bal), end) =>
        val days = ChronoUnit.DAYS.between(prev, end).toDouble
        (end, bal * math.pow(1 + daily, days) + monthly.toDouble)
      }
      .drop(1)
      .map((_, balance) => BigDecimal(balance))
  }

  def monthsBetween(from: LocalDate, to: LocalDate): Int =
    ChronoUnit.MONTHS.between(YearMonth.from(from), YearMonth.from(to)).toInt.max(0)

  def overview(saveUpInput: SaveUpInput, asOf: LocalDate): SaveUpOverview = {
    val progress =
      if (saveUpInput.targetAmount <= 0) BigDecimal(0)
      else
        (saveUpInput.currentValue / saveUpInput.targetAmount)
          .min(1)
          .setScale(4, RoundingMode.HALF_EVEN)
    saveUpInput.targetDate match {
      case Some(td) =>
        val months    = monthsBetween(asOf, td).min(MaxMonths)
        val projected =
          if (months == 0) saveUpInput.currentValue
          else
            path(
              saveUpInput.currentValue,
              saveUpInput.monthlyContribution,
              saveUpInput.expectedAnnualReturn,
              asOf,
              months
            ).last
        val health =
          if (saveUpInput.targetAmount <= 0) "not_applicable"
          else if (projected >= saveUpInput.targetAmount) "on_track"
          else if (projected >= saveUpInput.targetAmount * BigDecimal("0.9")) "at_risk"
          else "off_track"
        SaveUpOverview(
          progress,
          health,
          Some(money(projected)),
          Some(money(requiredMonthly(saveUpInput, asOf, months))),
          completion(saveUpInput, asOf),
          trajectory(saveUpInput, asOf, months)
        )
      case None =>
        val done   = completion(saveUpInput, asOf)
        val months = done.fold(MaxMonths.min(120))(d => monthsBetween(asOf, d).max(1))
        SaveUpOverview(
          progress,
          if (saveUpInput.targetAmount <= 0) "not_applicable"
          else if (done.isDefined) "on_track"
          else "off_track",
          None,
          None,
          done,
          trajectory(saveUpInput, asOf, months)
        )
    }
  }

  /**
    * The contribution that reaches the target by the deadline: FV is linear in the contribution.
    */
  def requiredMonthly(saveUpInput: SaveUpInput, asOf: LocalDate, months: Int): BigDecimal =
    if (months <= 0) (saveUpInput.targetAmount - saveUpInput.currentValue).max(0)
    else {
      val withNothing =
        path(
          saveUpInput.currentValue,
          BigDecimal(0),
          saveUpInput.expectedAnnualReturn,
          asOf,
          months
        ).last
      val perUnit =
        path(BigDecimal(0), BigDecimal(1), saveUpInput.expectedAnnualReturn, asOf, months).last
      ((saveUpInput.targetAmount - withNothing) / perUnit).max(0)
    }

  /**
    * The month end at which the nominal path first reaches the target, within the horizon.
    */
  def completion(saveUpInput: SaveUpInput, asOf: LocalDate): Option[LocalDate] =
    if (saveUpInput.currentValue >= saveUpInput.targetAmount) Some(asOf)
    else
      path(
        saveUpInput.currentValue,
        saveUpInput.monthlyContribution,
        saveUpInput.expectedAnnualReturn,
        asOf,
        MaxMonths
      )
        .zip(monthEnds(asOf, MaxMonths))
        .collectFirst { case (bal, d) if bal >= saveUpInput.targetAmount => d }

  def trajectory(saveUpInput: SaveUpInput, asOf: LocalDate, months: Int): List[SaveUpPoint] =
    if (months <= 0) Nil
    else {
      val returnSpread = BigDecimal("0.02")
      val expectedPath =
        path(
          saveUpInput.currentValue,
          saveUpInput.monthlyContribution,
          saveUpInput.expectedAnnualReturn,
          asOf,
          months
        )
      val optimisticPath =
        path(
          saveUpInput.currentValue,
          saveUpInput.monthlyContribution,
          saveUpInput.expectedAnnualReturn + returnSpread,
          asOf,
          months
        )
      val pessimisticPath = path(
        saveUpInput.currentValue,
        saveUpInput.monthlyContribution,
        (saveUpInput.expectedAnnualReturn - returnSpread).max(0),
        asOf,
        months
      )
      monthEnds(asOf, months).zip(expectedPath.zip(optimisticPath).zip(pessimisticPath)).map {
        case (monthEnd, ((expectedBalance, optimisticBalance), pessimisticBalance)) =>
          SaveUpPoint(
            YearMonth.from(monthEnd),
            money(expectedBalance),
            money(optimisticBalance),
            money(pessimisticBalance),
            money(saveUpInput.targetAmount)
          )
      }
    }

}
