package moneystack.model.accounting

import java.time.LocalDate

import moneystack.model.money.CurrencyCode

final case class FxRate(currency: CurrencyCode, date: LocalDate, rate: ExchangeRate)
