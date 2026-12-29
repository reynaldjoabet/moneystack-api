package moneystack.http.response.portfolio

import java.time.LocalDate

import moneystack.model.portfolio.*

final case class LoanSchedule(
    liability: Liability,
    monthlyPayment: BigDecimal,
    totalInterest: BigDecimal,
    payoffDate: Option[LocalDate],
    rows: List[LoanInstallment]
)
