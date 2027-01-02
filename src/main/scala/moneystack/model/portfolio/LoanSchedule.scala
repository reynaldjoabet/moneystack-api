package moneystack.model.portfolio

import java.time.LocalDate

final case class LoanSchedule(
    liability: Liability,
    monthlyPayment: BigDecimal,
    totalInterest: BigDecimal,
    payoffDate: Option[LocalDate],
    rows: List[LoanInstallment]
)
