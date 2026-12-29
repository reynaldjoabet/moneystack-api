package moneystack.model.portfolio

final case class VentureOverview(
    deal: VentureDeal,
    status: VentureStatus,
    metrics: VentureMetrics
)
