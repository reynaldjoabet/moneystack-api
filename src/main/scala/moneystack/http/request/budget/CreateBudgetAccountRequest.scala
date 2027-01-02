package moneystack.http.request.budget

import moneystack.model.budget.*
import moneystack.model.money.CurrencyCode
import moneystack.model.Title

final case class CreateBudgetAccountRequest(
    name: Title,
    kind: BudgetAccountKind,
    currency: CurrencyCode,
    openingBalanceMinor: Option[Long]
) {

  def toNewBudgetAccount: NewBudgetAccount = NewBudgetAccount(
    name = name,
    kind = kind,
    currency = currency,
    openingBalanceMinor = openingBalanceMinor
  )

}
