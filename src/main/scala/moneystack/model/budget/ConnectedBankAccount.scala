package moneystack.model.budget

import java.time.{Instant, LocalDate}

import moneystack.model.money.CurrencyCode
import moneystack.model.Title

/**
  * An account at a bank.
  *
  * @param balanceMinor
  *   what the provider said at `balanceAt`
  * @param budgetAccountId
  *   where its transactions go. None loads none
  * @param since
  *   older transactions are left out
  */
final case class ConnectedBankAccount(
    id: ConnectedBankAccountId,
    bankConnectionId: BankConnectionId,
    name: Title,
    institution: Option[Title],
    currency: CurrencyCode,
    balanceMinor: Option[Long],
    balanceAt: Option[Instant],
    budgetAccountId: Option[BudgetAccountId],
    since: Option[LocalDate]
)
