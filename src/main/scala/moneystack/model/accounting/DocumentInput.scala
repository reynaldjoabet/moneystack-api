package moneystack.model.accounting

import java.time.LocalDate

import moneystack.model.FreeText

/**
  * Issued in the contact's currency.
  *
  * @param dueDate
  *   None is 30 days after `date`
  */
final case class DocumentInput(
    contactId: ContactId,
    date: LocalDate,
    dueDate: Option[LocalDate],
    reference: Option[JournalRef],
    memo: Option[FreeText],
    exchangeRate: Option[ExchangeRate],
    lines: List[NewDocumentLine]
)
