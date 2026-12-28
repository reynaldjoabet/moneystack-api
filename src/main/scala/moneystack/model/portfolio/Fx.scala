package moneystack.model.portfolio

import java.time.LocalDate

import scala.collection.immutable.TreeMap

import moneystack.model.money.{CurrencyCode, FxQuote, FxTable}

/**
  * One unit of `from` is worth `rate` units of `to` from `date` onwards.
  */
type FxRate = FxQuote
val FxRate = FxQuote

extension (fxTable: FxTable) {

  def convert(
      amount: BigDecimal,
      fromCurrency: CurrencyCode,
      toCurrency: CurrencyCode,
      date: LocalDate
  ): Either[PortfolioError, BigDecimal] =
    fxTable
      .convertOpt(amount, fromCurrency, toCurrency, date)
      .toRight(PortfolioError.MissingFxRate(fromCurrency, toCurrency))

}

/**
  * Close prices by asset; a date uses the latest close on or before it.
  */
final class PriceTable private (closes: Map[AssetId, TreeMap[LocalDate, BigDecimal]]) {

  def close(assetId: AssetId, date: LocalDate): Option[BigDecimal] =
    closes.get(assetId).flatMap(_.rangeTo(date).lastOption.map(_._2))

}

object PriceTable {

  val empty: PriceTable = new PriceTable(Map.empty)

  def apply(quotes: List[Quote]): PriceTable =
    new PriceTable(
      quotes
        .groupBy(_.assetId)
        .view
        .mapValues(qs => TreeMap.from(qs.map(q => q.date -> q.close)))
        .toMap
    )

}
