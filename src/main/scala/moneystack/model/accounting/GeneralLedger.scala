package moneystack.model.accounting

import java.time.LocalDate

import moneystack.model.money.CurrencyCode

final case class GeneralLedger(
    from: LocalDate,
    to: LocalDate,
    currency: CurrencyCode,
    accounts: List[GeneralLedgerAccount]
)
