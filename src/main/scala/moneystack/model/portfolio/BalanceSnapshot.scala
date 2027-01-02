package moneystack.model.portfolio

import java.time.LocalDate

/**
  * A statement balance for a `Balances` account.
  *
  * @param invested
  *   the cumulative amount paid in
  */
final case class BalanceSnapshot(
    accountId: InvestmentAccountId,
    date: LocalDate,
    balance: BigDecimal,
    invested: BigDecimal
)
