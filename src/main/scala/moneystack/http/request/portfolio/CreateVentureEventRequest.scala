package moneystack.http.request.portfolio

import java.time.LocalDate

import moneystack.model.portfolio.*
import moneystack.model.FreeText

final case class CreateVentureEventRequest(
    kind: VentureEventKind,
    date: LocalDate,
    amount: Option[BigDecimal],
    valueAfter: Option[BigDecimal],
    manualCarry: Option[BigDecimal],
    notes: Option[FreeText]
) {

  def toNewVentureEvent: NewVentureEvent = NewVentureEvent(
    kind = kind,
    date = date,
    amount = amount,
    valueAfter = valueAfter,
    manualCarry = manualCarry,
    notes = notes
  )

}
