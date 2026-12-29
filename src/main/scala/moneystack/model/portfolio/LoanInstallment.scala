package moneystack.model.portfolio

import java.time.LocalDate

final case class LoanInstallment(
    number: Int,
    date: LocalDate,
    payment: BigDecimal,
    interest: BigDecimal,
    principal: BigDecimal,
    balance: BigDecimal
)
