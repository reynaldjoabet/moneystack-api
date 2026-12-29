package moneystack.model.error

import java.time.LocalDate

import moneystack.model.budget.*
import moneystack.model.money.CurrencyCode

enum BudgetError derives CanEqual {

  case BudgetAccountNotFound(id: BudgetAccountId)
  case CategoryNotFound(id: CategoryId)
  case PayeeNotFound(id: PayeeId)
  case TagNotFound(id: TagId)
  case TransactionNotFound(id: TransactionId)
  case BudgetNotFound(id: BudgetId)
  case RecurringTransactionNotFound(id: RecurringTransactionId)
  case RejectedRecurringTransactionNotFound(id: RejectedRecurringTransactionId)
  case ObjectiveNotFound(id: ObjectiveId)
  case RuleNotFound(id: RuleId)
  case TransactionTemplateNotFound(id: TransactionTemplateId)
  case ReadOnlyBudgetAccount(id: BudgetAccountId)
  case Invalid(reason: String)
  case MissingFxRate(from: CurrencyCode, to: CurrencyCode)
  case RecurringTransactionFinished(id: RecurringTransactionId)
  case AlreadyRecorded(id: RecurringTransactionId, due: LocalDate)
  case ImportFailed(errors: List[String])
  case ImportNotFound(id: ImportId)

  /**
    * Two accounts have transfers between them, which merging the accounts would delete.
    */
  case TransfersBetween(count: Int)

  /**
    * A trashed transaction can't come back: one with its id, import key or recurring transaction
    * occurrence is there now.
    */
  case RestoreBlocked(id: TransactionId)

  /**
    * The account is offered to or shared with as many people as it can be, or its owner has offered
    * as many accounts to this one as they may.
    */
  case TooManyInvitations

  /**
    * The user sees as many accounts of others as they can.
    */
  case TooManySharedBudgetAccounts

}
