package moneystack.model.portfolio

import java.util.UUID

import moneystack.model.Title

final case class NetWorthLine(id: UUID, name: Title, kind: String, value: BigDecimal)
