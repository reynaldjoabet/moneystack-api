package moneystack.http.request.budget

import java.time.LocalDate

final case class PayBody(date: Option[LocalDate], amountMinor: Option[Long])
