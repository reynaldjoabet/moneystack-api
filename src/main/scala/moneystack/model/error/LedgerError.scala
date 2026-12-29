package moneystack.model.error

import java.time.LocalDate
import java.util.UUID

import moneystack.model.accounting.*
import moneystack.model.money.CurrencyCode

enum LedgerError derives CanEqual {

  // journal
  case TooFewLines
  case Unbalanced(debitMinor: Long, creditMinor: Long)
  case AmountTooLarge
  case UnknownAccount(id: LedgerAccountId)
  case InactiveAccount(code: AccountCode)
  case CurrencyMismatch(code: AccountCode, account: CurrencyCode, entry: CurrencyCode)
  case PeriodLocked(date: LocalDate, lockThrough: LocalDate)
  case MissingExchangeRate(currency: CurrencyCode, date: LocalDate)
  case DuplicateAccountCode(code: AccountCode)
  case UnknownParent(id: LedgerAccountId)
  case ParentTypeMismatch(parent: RootType, child: RootType)
  case EntryNotFound(id: JournalEntryId)
  case AlreadyReversed(id: JournalEntryId, reversal: JournalEntryId)
  case DuplicatePosting(source: JournalSource, sourceId: UUID)
  case InvalidPeriod(from: LocalDate, to: LocalDate)
  // catalog
  case DuplicateCode(kind: String, code: String)
  case UnknownContact(id: ContactId)
  case InactiveContact(id: ContactId)
  case ContactKindMismatch(id: ContactId, expected: String)
  case UnknownTaxRate(id: TaxRateId)
  case InactiveTaxRate(code: TaxCode)
  case UnknownItem(id: ItemId)
  case InactiveItem(sku: Sku)
  case NotAnInventoryItem(sku: Sku)
  case WrongAccountType(code: AccountCode, expected: String)
  // documents & settlements
  case NoLines
  case ZeroTotal
  case LineAccountRequired(lineNo: Int)
  case LinePriceRequired(lineNo: Int)
  case DueBeforeIssue(date: LocalDate, dueDate: LocalDate)
  case InsufficientStock(sku: Sku, onHand: BigDecimal, requested: BigDecimal)
  case StockAlreadyConsumed(sku: Sku, onHand: BigDecimal, received: BigDecimal)
  case DocumentNotFound(id: DocumentId)
  case SettlementNotFound(id: SettlementId)
  case AlreadyVoided(on: LocalDate)
  case DocumentHasPayments
  case VoidBeforeIssue(issued: LocalDate, voided: LocalDate)
  case AllocationMismatch(documentId: DocumentId, reason: String)
  case OverAllocation(documentId: DocumentId, openMinor: Long, requestedMinor: Long)
  // banking
  case BankTransactionNotFound(id: BankTransactionId)
  case InvalidTransactionState(status: String, action: String)
  case InvalidRule(reason: String)
  // drafts, recurring documents, cash and reconciliation
  case DraftNotFound(id: DraftId)
  case RecurringDocumentNotFound(id: RecurringDocumentId)
  case InvalidDraft(reason: String)
  case ReconciliationNotFound(id: ReconciliationId)
  case ReconciliationClosed
  case ReconciliationUnbalanced(differenceMinor: Long)
  case LineNotOnAccount(entryId: JournalEntryId, lineNo: Int)

}
