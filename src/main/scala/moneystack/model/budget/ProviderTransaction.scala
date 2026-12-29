package moneystack.model.budget

import java.time.LocalDate

/**
  * @param amount
  *   in major units, below zero for money that left the account
  * @param merchant
  *   who was paid, if the provider knows it
  */
final case class ProviderTransaction(
    id: ProviderTransactionId,
    date: LocalDate,
    amount: BigDecimal,
    description: String,
    merchant: Option[String],
    note: Option[String] = None
) derives CanEqual
