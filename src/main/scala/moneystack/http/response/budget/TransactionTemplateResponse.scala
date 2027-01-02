package moneystack.http.response.budget

import java.time.Instant

import moneystack.model.{FreeText, Title}
import moneystack.model.budget.{
  BudgetAccountId,
  CategoryId,
  PayeeId,
  TagId,
  TransactionKind,
  TransactionTemplate,
  TransactionTemplateId
}

/**
  * A [[TransactionTemplate]] without its owner, who is always the caller.
  */
final case class TransactionTemplateResponse(
    id: TransactionTemplateId,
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

object TransactionTemplateResponse {

  def from(transactionTemplate: TransactionTemplate): TransactionTemplateResponse =
    TransactionTemplateResponse(
      id = transactionTemplate.id,
      name = transactionTemplate.name,
      budgetAccountId = transactionTemplate.budgetAccountId,
      kind = transactionTemplate.kind,
      amountMinor = transactionTemplate.amountMinor,
      title = transactionTemplate.title,
      note = transactionTemplate.note,
      categoryId = transactionTemplate.categoryId,
      payeeId = transactionTemplate.payeeId,
      tags = transactionTemplate.tags,
      toBudgetAccountId = transactionTemplate.toBudgetAccountId,
      createdAt = transactionTemplate.createdAt
    )

}
