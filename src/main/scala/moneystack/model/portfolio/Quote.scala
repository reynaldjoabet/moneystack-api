package moneystack.model.portfolio

import java.time.LocalDate

final case class Quote(assetId: AssetId, date: LocalDate, close: BigDecimal)
