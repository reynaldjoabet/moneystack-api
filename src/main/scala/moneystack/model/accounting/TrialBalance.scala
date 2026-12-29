package moneystack.model.accounting

import java.time.LocalDate

import moneystack.model.money.{AmountMinor, CurrencyCode}

final case class TrialBalance(
    asOf: LocalDate,
    currency: CurrencyCode,
    rows: List[TrialBalanceLine],
    totalDebitMinor: AmountMinor,
    totalCreditMinor: AmountMinor
)
