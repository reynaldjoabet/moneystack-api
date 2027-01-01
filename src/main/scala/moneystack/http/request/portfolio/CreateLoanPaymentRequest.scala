package moneystack.http.request.portfolio

import java.time.LocalDate

/**
  * A payment of `amount`; the parts left out are worked out (see `Amortization.splitPayment`).
  */
final case class CreateLoanPaymentRequest(
    date: LocalDate,
    amount: BigDecimal,
    principal: Option[BigDecimal],
    interest: Option[BigDecimal],
    fees: Option[BigDecimal]
)
