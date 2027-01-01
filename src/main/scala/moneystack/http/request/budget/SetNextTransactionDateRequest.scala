package moneystack.http.request.budget

import java.time.LocalDate

/**
  * Without a date, the occurrence goes back to its scheduled day.
  */
final case class SetNextTransactionDateRequest(date: Option[LocalDate])
