package moneystack.model.budget

import java.util.UUID

import io.github.iltotore.iron.*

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

type RuleId = RuleId.T
object RuleId extends RefinedType[UUID, Pure] {
  given CanEqual[T, T] = CanEqual.derived
}

type ImportId = ImportId.T
object ImportId extends RefinedType[UUID, Pure] {
  given CanEqual[T, T] = CanEqual.derived
}
