package moneystack.http.request.accounting

import moneystack.model.Title

final case class NewBankTransaction(
    date: java.time.LocalDate,
    description: Title,
    amountMinor: Long,
    externalId: Option[String]
)
