package moneystack.model.accounting

import java.time.LocalDate

import moneystack.model.money.CurrencyCode

/**
  * A document's position as of a date, for aging (amounts in document currency unless `Base`).
  */
final case class OpenItem(
    documentId: DocumentId,
    number: String,
    contactId: ContactId,
    date: LocalDate,
    dueDate: LocalDate,
    currency: CurrencyCode,
    totalMinor: Long,
    paidMinor: Long,
    controlBaseMinor: Long,
    paidBaseMinor: Long
) {

  def openMinor: Long     = totalMinor - paidMinor
  def openBaseMinor: Long = controlBaseMinor - paidBaseMinor

}
