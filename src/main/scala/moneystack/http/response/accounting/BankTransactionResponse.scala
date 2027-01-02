package moneystack.http.response.accounting

import java.time.{Instant, LocalDate}

import moneystack.model.accounting.{
  BankRuleId,
  BankTransaction,
  BankTransactionId,
  BankTransactionStatus,
  ContactId,
  JournalEntryId,
  LedgerAccountId
}
import moneystack.model.Title

/**
  * A [[BankTransaction]] without `postingId`: `entryId` already says which journal entry it is.
  */
final case class BankTransactionResponse(
    id: BankTransactionId,
    accountId: LedgerAccountId,
    date: LocalDate,
    description: Title,
    amountMinor: Long,
    externalId: Option[String],
    status: BankTransactionStatus,
    ruleId: Option[BankRuleId],
    categoryAccountId: Option[LedgerAccountId],
    contactId: Option[ContactId],
    entryId: Option[JournalEntryId],
    createdAt: Instant
)

object BankTransactionResponse {

  def from(bankTransaction: BankTransaction): BankTransactionResponse = BankTransactionResponse(
    id = bankTransaction.id,
    accountId = bankTransaction.accountId,
    date = bankTransaction.date,
    description = bankTransaction.description,
    amountMinor = bankTransaction.amountMinor,
    externalId = bankTransaction.externalId,
    status = bankTransaction.status,
    ruleId = bankTransaction.ruleId,
    categoryAccountId = bankTransaction.categoryAccountId,
    contactId = bankTransaction.contactId,
    entryId = bankTransaction.entryId,
    createdAt = bankTransaction.createdAt
  )

}
