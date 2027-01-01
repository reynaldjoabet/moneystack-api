package moneystack.http.request.accounting

import java.time.LocalDate

import moneystack.model.accounting.*
import moneystack.model.FreeText

/**
  * Issued in the contact's currency; `dueDate` defaults to 30 days after `date`.
  */
final case class SaveDocumentRequest(
    contactId: ContactId,
    date: LocalDate,
    dueDate: Option[LocalDate],
    reference: Option[JournalRef],
    memo: Option[FreeText],
    exchangeRate: Option[ExchangeRate],
    lines: List[NewLine]
)
