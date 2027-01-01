package moneystack.http.request.portfolio

import java.time.LocalDate

import moneystack.model.Title

final case class AddAssetValuationRequest(date: LocalDate, value: BigDecimal, source: Option[Title])
