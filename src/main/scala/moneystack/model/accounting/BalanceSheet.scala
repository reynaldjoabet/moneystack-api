package moneystack.model.accounting

import java.time.LocalDate

import moneystack.model.money.{AmountMinor, CurrencyCode}

final case class BalanceSheet(
    asOf: LocalDate,
    currency: CurrencyCode,
    currentAssets: ReportSection,
    fixedAssets: ReportSection,
    nonCurrentAssets: ReportSection,
    totalAssetsMinor: AmountMinor,
    currentLiabilities: ReportSection,
    longTermLiabilities: ReportSection,
    totalLiabilitiesMinor: AmountMinor,
    equity: ReportSection,
    retainedEarningsMinor: AmountMinor,
    totalEquityMinor: AmountMinor,
    totalLiabilitiesAndEquityMinor: AmountMinor
)
