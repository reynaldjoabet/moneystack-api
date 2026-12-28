package moneystack.model.budget

import java.util.UUID

import io.github.iltotore.iron.*
import io.github.iltotore.iron.constraint.all.*

type BudgetAccountId = BudgetAccountId.T
object BudgetAccountId extends RefinedType[UUID, Pure] {
  given CanEqual[T, T] = CanEqual.derived
}

type CategoryId = CategoryId.T
object CategoryId extends RefinedType[UUID, Pure] {
  given CanEqual[T, T] = CanEqual.derived
}

type PayeeId = PayeeId.T
object PayeeId extends RefinedType[UUID, Pure] {
  given CanEqual[T, T] = CanEqual.derived
}

type TagId = TagId.T
object TagId extends RefinedType[UUID, Pure] {
  given CanEqual[T, T] = CanEqual.derived
}

type TransactionId = TransactionId.T
object TransactionId extends RefinedType[UUID, Pure] {
  given CanEqual[T, T] = CanEqual.derived
}

type BudgetId = BudgetId.T
object BudgetId extends RefinedType[UUID, Pure] {
  given CanEqual[T, T] = CanEqual.derived
}

type RecurringTransactionId = RecurringTransactionId.T
object RecurringTransactionId extends RefinedType[UUID, Pure] {
  given CanEqual[T, T] = CanEqual.derived
}

type RejectedRecurringTransactionId = RejectedRecurringTransactionId.T
object RejectedRecurringTransactionId extends RefinedType[UUID, Pure] {
  given CanEqual[T, T] = CanEqual.derived
}

type ObjectiveId = ObjectiveId.T
object ObjectiveId extends RefinedType[UUID, Pure] {
  given CanEqual[T, T] = CanEqual.derived
}

type TransactionTemplateId = TransactionTemplateId.T
object TransactionTemplateId extends RefinedType[UUID, Pure] {
  given CanEqual[T, T] = CanEqual.derived
}

type RuleId = RuleId.T
object RuleId extends RefinedType[UUID, Pure] {
  given CanEqual[T, T] = CanEqual.derived
}

type ImportId = ImportId.T
object ImportId extends RefinedType[UUID, Pure] {
  given CanEqual[T, T] = CanEqual.derived
}

type AttachmentId = AttachmentId.T
object AttachmentId extends RefinedType[UUID, Pure] { given CanEqual[T, T] = CanEqual.derived }

/**
  * What a user calls a file. Without what could lead to another folder, or show another name than
  * it is.
  */
type FileName = FileName.T
object FileName
    extends RefinedSubtype[
      String,
      Not[Blank] & MaxLength[255] & Match["""[^/\\\p{Cntrl}\p{Cf}\p{Cs}]+"""]
    ] {

  private val Unwanted = """[\p{Cntrl}\p{Cf}\p{Cs}]""".r

  /**
    * The nearest one that is allowed.
    */
  def cleaned(text: String): FileName =
    either(Unwanted.replaceAllIn(text.replaceAll("[/\\\\]", "_"), "").take(255).trim)
      .getOrElse(FileName("attachment"))

}

type BankConnectionId = BankConnectionId.T
object BankConnectionId extends RefinedType[UUID, Pure] {
  given CanEqual[T, T] = CanEqual.derived
}

type ConnectedBankAccountId = ConnectedBankAccountId.T
object ConnectedBankAccountId extends RefinedType[UUID, Pure] {
  given CanEqual[T, T] = CanEqual.derived
}

// Some have spaces
private type ProviderIdText = DescribedAs[
  Match["[^\\p{Cntrl}\\p{Cf}\\p{Cs}]{1,255}"],
  "Should have no control characters, and at most 255 characters"
]

/**
  * What a provider calls an account. Unique within a connection.
  */
type ProviderAccountId = ProviderAccountId.T
object ProviderAccountId extends RefinedType[String, ProviderIdText] {
  given CanEqual[T, T] = CanEqual.derived
}

/**
  * What a provider calls a transaction. Unique within an account.
  */
type ProviderTransactionId = ProviderTransactionId.T
object ProviderTransactionId extends RefinedType[String, ProviderIdText] {
  given CanEqual[T, T] = CanEqual.derived
}
