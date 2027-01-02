package moneystack.http.request.portfolio

import java.time.LocalDate

import moneystack.model.portfolio.NewLoanPayment

/**
  * A payment of `amount`; the parts left out are worked out (see `Amortization.splitPayment`).
  */
final case class CreateLoanPaymentRequest(
    date: LocalDate,
    amount: BigDecimal,
    principal: Option[BigDecimal],
    interest: Option[BigDecimal],
    fees: Option[BigDecimal]
) {

  def toNewLoanPayment: NewLoanPayment = NewLoanPayment(
    date = date,
    amount = amount,
    principal = principal,
    interest = interest,
    fees = fees
  )

}
