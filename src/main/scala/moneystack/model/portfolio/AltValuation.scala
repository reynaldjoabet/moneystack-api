package moneystack.model.portfolio

import java.time.LocalDate

import moneystack.model.Title

final case class AltValuation(
    assetId: AltAssetId,
    date: LocalDate,
    value: BigDecimal,
    source: Title
)
