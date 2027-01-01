package moneystack.http.request.budget

import java.time.LocalDate

final case class PayRecurringTransactionRequest(date: Option[LocalDate], amountMinor: Option[Long])
