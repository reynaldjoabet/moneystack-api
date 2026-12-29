package moneystack.model.portfolio

import java.time.{Instant, LocalDate}

import moneystack.model.FreeText

/**
  * What happened to a deal after the first payment.
  *
  * @param amount
  *   before the manager's part
  * @param manualCarry
  *   the manager's part, if it differs from the one that is worked out
  */
final case class VentureEvent(
    id: VentureEventId,
    dealId: VentureDealId,
    kind: VentureEventKind,
    date: LocalDate,
    amount: Option[BigDecimal],
    valueAfter: Option[BigDecimal],
    manualCarry: Option[BigDecimal],
    notes: Option[FreeText],
    createdAt: Instant
)
