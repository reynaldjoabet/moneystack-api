package moneystack.http.request.accounting

import java.time.LocalDate

import moneystack.model.accounting.*
import moneystack.model.money.CurrencyCode

final case class SetExchangeRateRequest(currency: CurrencyCode, date: LocalDate, rate: ExchangeRate)
