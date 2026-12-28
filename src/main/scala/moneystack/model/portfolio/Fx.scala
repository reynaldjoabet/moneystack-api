package moneystack.model.portfolio

import java.time.LocalDate

import cats.syntax.all.*
import moneystack.model.money.{CurrencyCode, DatedValues, FxTable}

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

  /**
    * The rate of each of `fromCurrencies`, to convert many amounts of one day.
    */
  def ratesOn(
      fromCurrencies: List[CurrencyCode],
      toCurrency: CurrencyCode,
      date: LocalDate
  ): Either[PortfolioError, Map[CurrencyCode, BigDecimal]] =
    fromCurrencies.distinct
      .traverse(fromCurrency =>
        fxTable
          .rate(fromCurrency, toCurrency, date)
          .map(fromCurrency -> _)
          .toRight(PortfolioError.MissingFxRate(fromCurrency, toCurrency))
      )
      .map(_.toMap)

}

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
