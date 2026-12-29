package moneystack.model.accounting

import java.time.LocalDate

import moneystack.model.money.{AmountMinor, CurrencyCode}

final case class ProfitAndLoss(
    from: LocalDate,
    to: LocalDate,
    currency: CurrencyCode,
    income: ReportSection,
    costOfSales: ReportSection,
    grossProfitMinor: AmountMinor,
    expenses: ReportSection,
    operatingIncomeMinor: AmountMinor,
    otherIncome: ReportSection,
    otherExpenses: ReportSection,
    netIncomeMinor: AmountMinor
)
