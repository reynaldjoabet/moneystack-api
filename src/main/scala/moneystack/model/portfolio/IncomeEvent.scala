package moneystack.model.portfolio

import java.time.LocalDate

import moneystack.model.money.CurrencyCode

final case class IncomeEvent(
    activityId: ActivityId,
    accountId: InvestmentAccountId,
    assetId: Option[AssetId],
    kind: ActivityType,
    date: LocalDate,
    currency: CurrencyCode,
    amount: BigDecimal,
    amountBase: BigDecimal
)
