package moneystack.model.portfolio

import java.time.LocalDate

/**
  * Money crossing the account boundary, in base currency (positive in).
  *
  * @param counterAccount
  *   set for transfers, which only count as flows when the other side is outside the measured scope
  */
final case class CashFlow(
    date: LocalDate,
    amountBase: BigDecimal,
    transfer: Boolean,
    counterAccount: Option[InvestmentAccountId]
)
