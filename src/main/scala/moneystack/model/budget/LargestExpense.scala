package moneystack.model.budget

import java.time.LocalDate

import moneystack.model.money.CurrencyCode

final case class LargestExpense(
    id: TransactionId,
    currency: CurrencyCode,
    date: LocalDate,
    amountMinor: Long
)
