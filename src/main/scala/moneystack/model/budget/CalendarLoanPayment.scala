package moneystack.model.budget

import java.time.LocalDate

import moneystack.model.money.CurrencyCode
import moneystack.model.portfolio.{LiabilityId, UpcomingLoanPayment}
import moneystack.model.Title

/**
  * A payment due on one of the loans in the user's portfolio. A loan says nothing about the account
  * it is paid from, so it belongs to none.
  */
final case class CalendarLoanPayment(
    liabilityId: LiabilityId,
    title: Title,
    due: LocalDate,
    amountMinor: Long,
    currency: CurrencyCode
)

object CalendarLoanPayment {

  /**
    * The portfolio counts in whole units with decimals, the budget in hundredths.
    */
  def of(upcomingLoanPayment: UpcomingLoanPayment): CalendarLoanPayment =
    CalendarLoanPayment(
      upcomingLoanPayment.liabilityId,
      upcomingLoanPayment.name,
      upcomingLoanPayment.due,
      (upcomingLoanPayment.amount * 100).toLongExact,
      upcomingLoanPayment.currency
    )

}
