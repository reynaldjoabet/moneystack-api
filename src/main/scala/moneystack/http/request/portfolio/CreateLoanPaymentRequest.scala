package moneystack.http.request.portfolio

import java.time.LocalDate

import moneystack.model.portfolio.NewLoanPayment

final case class CreateLoanPaymentRequest(
    date: LocalDate,
    amount: BigDecimal,
    principal: Option[BigDecimal],
    interest: Option[BigDecimal],
    fees: Option[BigDecimal]
) {

  def newLoanPayment: NewLoanPayment = NewLoanPayment(
    date = date,
    amount = amount,
    principal = principal,
    interest = interest,
    fees = fees
  )

}
