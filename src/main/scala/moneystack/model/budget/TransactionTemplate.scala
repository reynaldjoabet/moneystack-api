package moneystack.model.budget

import java.time.Instant

import moneystack.model.{FreeText, Title}
import resourceserver.model.jose.Subject

/**
  * What a transaction that is recorded often starts from.
  *
  * @param amountMinor
  *   without it, the amount is asked for each time
  */
final case class TransactionTemplate(
    id: TransactionTemplateId,
    ownerId: Subject,
    name: Title,
    budgetAccountId: BudgetAccountId,
    kind: TransactionKind,
    amountMinor: Option[Long],
    title: Title,
    note: Option[FreeText],
    categoryId: Option[CategoryId],
    payeeId: Option[PayeeId],
    tags: List[TagId],
    toBudgetAccountId: Option[BudgetAccountId],
    createdAt: Instant
)

object TransactionTemplate {
  val MaxPerOwner = 200
}
