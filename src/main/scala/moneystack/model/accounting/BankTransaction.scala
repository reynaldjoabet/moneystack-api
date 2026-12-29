package moneystack.model.accounting

import java.time.{Instant, LocalDate}
import java.util.UUID

import moneystack.model.Title

/**
  * A line from a bank feed, in the bank account's currency. Positive amounts are deposits, negative
  * withdrawals. Categorising posts a journal entry against `categoryAccountId`; `postingId` is that
  * posting's source id.
  */
final case class BankTransaction(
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
    postingId: Option[UUID],
    createdAt: Instant
) {
  def isDeposit: Boolean = amountMinor > 0L
}
