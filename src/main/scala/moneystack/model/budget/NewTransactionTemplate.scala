package moneystack.model.budget

import moneystack.model.{FreeText, Title}

final case class NewTransactionTemplate(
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
)
