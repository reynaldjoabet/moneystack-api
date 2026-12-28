package moneystack.service.budget

import moneystack.model.budget.*
import moneystack.model.money.FxTable

/**
  * What the reading services need next to the sums of the database: the wallets a user can see, the
  * categories and the rates.
  */
final case class BudgetSnapshot(
    wallets: List[Wallet],
    categories: List[Category],
    fx: FxTable
) {

  val walletsById: Map[WalletId, Wallet] = wallets.map(w => w.id -> w).toMap

}
