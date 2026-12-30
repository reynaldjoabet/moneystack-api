package moneystack.model.budget

import java.time.LocalDate

import moneystack.model.money.{CurrencyCode, FxTable}
import moneystack.model.Period

/**
  * The amounts of one currency that are within limits given in another. The rate changes from day
  * to day, so from each of `starts` until the next, an amount must be from `lowest` to `highest`.
  * This way the database only compares, and the rates and the rounding stay here.
  */
final case class AmountLimits(
    starts: List[LocalDate],
    lowest: List[Long],
    highest: List[Long]
)

object AmountLimits {

  /**
    * `None` without a rate between the two currencies.
    */
  def apply(
      fxTable: FxTable,
      fromCurrency: CurrencyCode,
      toCurrency: CurrencyCode,
      period: Period,
      min: Option[Long],
      max: Option[Long]
  ): Option[AmountLimits] = {
    val steps = fxTable.steps(fromCurrency, toCurrency, period.from, period.to)
    Option.when(steps.nonEmpty)(
      AmountLimits(
        steps.map((date, _) => date),
        steps.map((_, rate) => min.fold(0L)(m => reaching(BigDecimal(m), rate).toLong)),
        steps.map((_, rate) =>
          max.fold(Long.MaxValue)(m => (reaching(BigDecimal(m) + 1, rate) - 1).toLong)
        )
      )
    )
  }

  /**
    * The smallest amount, from 0, that is at least `limit` after converting and rounding it.
    */
  private def reaching(limit: BigDecimal, rate: BigDecimal): BigDecimal = {
    def enough(amount: BigDecimal) = Reports.rounded(amount * rate) >= limit
    // Right but for the rounding of a half
    val near = ((limit - BigDecimal("0.5")) / rate)
      .setScale(0, BigDecimal.RoundingMode.CEILING)
      .max(0)
      .min(BigDecimal(Long.MaxValue) - 1)
    if (near > 0 && enough(near - 1)) near - 1
    else if (enough(near)) near
    else near + 1
  }

}
