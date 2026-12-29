package moneystack.model.portfolio

import java.time.LocalDate

import cats.syntax.all.*
import moneystack.model.error.PortfolioError
import moneystack.model.money.{CurrencyCode, FxTable}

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
