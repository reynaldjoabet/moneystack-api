package moneystack.http.request.budget

import moneystack.model.{FreeText, Title}
import moneystack.model.budget.*

final case class CreateTransactionTemplateRequest(
    name: Title,
    budgetAccountId: BudgetAccountId,
    kind: TransactionKind,
    amountMinor: Option[Long],
    title: Title,
    note: Option[FreeText],
    categoryId: Option[CategoryId],
    payeeId: Option[PayeeId],
    tags: Option[List[TagId]],
    toBudgetAccountId: Option[BudgetAccountId]
) {

  def toNewTransactionTemplate: NewTransactionTemplate = NewTransactionTemplate(
    name = name,
    budgetAccountId = budgetAccountId,
    kind = kind,
    amountMinor = amountMinor,
    title = title,
    note = note,
    categoryId = categoryId,
    payeeId = payeeId,
    tags = tags,
    toBudgetAccountId = toBudgetAccountId
  )

}
