package moneystack.model.portfolio

/**
  * @param events
  *   oldest first, also those after the day of the metrics
  */
final case class VentureDetails(
    deal: VentureDeal,
    status: VentureStatus,
    metrics: VentureMetrics,
    events: List[VentureEventOutcome]
)
