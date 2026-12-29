package moneystack.model.budget

import java.time.LocalDate

/**
  * A day's recorded income and spending, what is planned for it, and the balance of all accounts as
  * it ends, less the loan payments due by then.
  */
final case class CalendarDay(
    date: LocalDate,
    incomeMinor: Long,
    expenseMinor: Long,
    transactions: Int,
    planned: List[CalendarPayment],
    balanceMinor: Long,
    loanPayments: List[CalendarLoanPayment] = Nil
)
