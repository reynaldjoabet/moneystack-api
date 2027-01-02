package moneystack.http.request.budget

import java.time.LocalDate

import moneystack.model.budget.{BankAccountLink, BudgetAccountId}

final case class LinkBankAccountRequest(
    budgetAccountId: Option[BudgetAccountId],
    since: Option[LocalDate]
) {

  def bankAccountLink: BankAccountLink = BankAccountLink(
    budgetAccountId = budgetAccountId,
    since = since
  )

}
