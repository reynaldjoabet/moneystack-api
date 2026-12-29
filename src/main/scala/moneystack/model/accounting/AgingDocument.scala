package moneystack.model.accounting

import java.time.LocalDate

import moneystack.model.money.{AmountMinor, CurrencyCode}

final case class AgingDocument(
    documentId: DocumentId,
    number: String,
    contactId: ContactId,
    dueDate: LocalDate,
    daysOverdue: Long,
    currency: CurrencyCode,
    openMinor: AmountMinor,
    openBaseMinor: AmountMinor
)
