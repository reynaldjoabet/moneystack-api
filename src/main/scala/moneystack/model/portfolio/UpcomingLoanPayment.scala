package moneystack.model.portfolio

import java.time.LocalDate

import moneystack.model.money.CurrencyCode
import moneystack.model.Title

/**
  * A payment of a loan that is still to come.
  *
  * @param number
  *   counts from the first payment of the loan
  * @param balance
  *   what is owed after it
  */
final case class UpcomingLoanPayment(
    liabilityId: LiabilityId,
    name: Title,
    currency: CurrencyCode,
    number: Int,
    due: LocalDate,
    amount: BigDecimal,
    interest: BigDecimal,
    principal: BigDecimal,
    balance: BigDecimal
)
