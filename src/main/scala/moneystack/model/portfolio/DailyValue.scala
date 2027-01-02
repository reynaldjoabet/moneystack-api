package moneystack.model.portfolio

import java.time.LocalDate

/**
  * Value of a scope at the end of `date`, in base currency.
  *
  * @param flow
  *   that day's external flow
  */
final case class DailyValue(
    date: LocalDate,
    investments: BigDecimal,
    cash: BigDecimal,
    total: BigDecimal,
    costBasis: BigDecimal,
    netContribution: BigDecimal,
    flow: BigDecimal
)
