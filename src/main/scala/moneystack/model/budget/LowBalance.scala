package moneystack.model.budget

import java.time.LocalDate

import moneystack.model.money.CurrencyCode
import moneystack.model.Title

/**
  * The first day a cash account is expected to end below zero, in its own currency, and the largest
  * payment that day.
  */
final case class LowBalance(
    budgetAccountId: BudgetAccountId,
    name: Title,
    currency: CurrencyCode,
    date: LocalDate,
    balanceMinor: Long,
    causedBy: Option[CalendarPayment]
)
