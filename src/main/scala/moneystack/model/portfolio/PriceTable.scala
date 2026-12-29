package moneystack.model.portfolio

import java.time.LocalDate

import moneystack.model.money.DatedValues

/**
  * Close prices by asset; a date uses the latest close on or before it.
  */
final class PriceTable private (closes: Map[AssetId, DatedValues]) {

  def close(assetId: AssetId, date: LocalDate): Option[BigDecimal] =
    closes.get(assetId).flatMap(_.on(date))

}

object PriceTable {

  val empty: PriceTable = new PriceTable(Map.empty)

  def apply(quotes: List[Quote]): PriceTable =
    new PriceTable(
      quotes
        .groupBy(_.assetId)
        .view
        .mapValues(qs => DatedValues(qs.map(q => q.date -> q.close)))
        .toMap
    )

}
