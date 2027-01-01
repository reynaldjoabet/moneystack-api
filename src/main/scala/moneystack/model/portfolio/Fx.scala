package moneystack.model.portfolio

import java.time.LocalDate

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

}
