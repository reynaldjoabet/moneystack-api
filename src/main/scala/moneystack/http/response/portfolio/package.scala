package moneystack.http.response.portfolio

import java.time.YearMonth

import moneystack.http.response.ResponseEncoder
import moneystack.http.response.ResponseEncoder.keyed
import moneystack.model.money.CurrencyCode
import moneystack.model.portfolio.*
import io.github.iltotore.iron.jsoniter.given

// ---- entities ----
given ResponseEncoder[InvestmentAccount] =
  ResponseEncoder.derived[InvestmentAccountResponse].contramap(InvestmentAccountResponse.from)

given ResponseEncoder[BalanceSnapshot] = ResponseEncoder.derived[BalanceSnapshot]
given ResponseEncoder[Asset]           = ResponseEncoder.derived[Asset]
given ResponseEncoder[PriceAlert]      = ResponseEncoder.derived[PriceAlert]
given ResponseEncoder[PriceSource]     = ResponseEncoder.derived[PriceSource]
given ResponseEncoder[Classification]  = ResponseEncoder.derived[Classification]
given ResponseEncoder[Quote]           = ResponseEncoder.derived[Quote]

given ResponseEncoder[Activity] =
  ResponseEncoder.derived[ActivityResponse].contramap(ActivityResponse.from)

given ResponseEncoder[AllocationTarget] =
  ResponseEncoder.derived[AllocationTargetResponse].contramap(AllocationTargetResponse.from)

given ResponseEncoder[ContributionLimit] =
  ResponseEncoder.derived[ContributionLimitResponse].contramap(ContributionLimitResponse.from)

given ResponseEncoder[GoalFunding] = ResponseEncoder.derived[GoalFunding]
given ResponseEncoder[Goal]        = ResponseEncoder.derived[GoalResponse].contramap(GoalResponse.from)

given ResponseEncoder[AltAsset] =
  ResponseEncoder.derived[AltAssetResponse].contramap(AltAssetResponse.from)

given ResponseEncoder[AltValuation] = ResponseEncoder.derived[AltValuation]

given ResponseEncoder[Liability] =
  ResponseEncoder.derived[LiabilityResponse].contramap(LiabilityResponse.from)

given ResponseEncoder[LiabilityStatement] = ResponseEncoder.derived[LiabilityStatement]
given ResponseEncoder[LoanPayment]        = ResponseEncoder.derived[LoanPayment]

given ResponseEncoder[VenturePlatform] =
  ResponseEncoder.derived[VenturePlatformResponse].contramap(VenturePlatformResponse.from)

given ResponseEncoder[VentureDeal] =
  ResponseEncoder.derived[VentureDealResponse].contramap(VentureDealResponse.from)

given ResponseEncoder[VentureEvent] = ResponseEncoder.derived[VentureEvent]

// ---- read models ----
given ResponseEncoder[HoldingView] = ResponseEncoder.derived[HoldingView]
given ResponseEncoder[Holdings]    = ResponseEncoder.derived[Holdings]
given ResponseEncoder[DailyValue]  = ResponseEncoder.derived[DailyValue]
given ResponseEncoder[Returns]     = ResponseEncoder.derived[Returns]
given ResponseEncoder[ReturnPoint] = ResponseEncoder.derived[ReturnPoint]

given ResponseEncoder[PerformanceReport] =
  ResponseEncoder.derived[PerformanceReport]

private final case class DisposalFields(
    activityId: ActivityId,
    accountId: InvestmentAccountId,
    assetId: AssetId,
    date: java.time.LocalDate,
    quantity: BigDecimal,
    proceeds: BigDecimal,
    cost: BigDecimal,
    currency: CurrencyCode,
    proceedsBase: BigDecimal,
    costBase: BigDecimal,
    realized: BigDecimal,
    realizedBase: BigDecimal
) derives ResponseEncoder

given ResponseEncoder[Disposal] = ResponseEncoder[DisposalFields].contramap(d =>
  DisposalFields(
    d.activityId,
    d.accountId,
    d.assetId,
    d.date,
    d.quantity,
    d.proceeds,
    d.cost,
    d.currency,
    d.proceedsBase,
    d.costBase,
    d.realized,
    d.realizedBase
  )
)

given ResponseEncoder[RealizedGains] =
  ResponseEncoder.derived[RealizedGains]

private final case class MonthAmount(month: YearMonth, amount: BigDecimal) derives ResponseEncoder

private final case class AssetAmount(assetId: AssetId, amount: BigDecimal) derives ResponseEncoder

given ResponseEncoder[IncomeSummary] = {
  given ResponseEncoder[(YearMonth, BigDecimal)] =
    ResponseEncoder[MonthAmount].contramap(MonthAmount(_, _))
  given ResponseEncoder[(AssetId, BigDecimal)] =
    ResponseEncoder[AssetAmount].contramap(AssetAmount(_, _))
  ResponseEncoder.derived[IncomeSummary]
}

given ResponseEncoder[Slice]          = ResponseEncoder.derived[Slice]
given ResponseEncoder[CategoryDrift]  = ResponseEncoder.derived[CategoryDrift]
given ResponseEncoder[RebalanceTrade] = ResponseEncoder.derived[RebalanceTrade]
given ResponseEncoder[LimitProgress]  = ResponseEncoder.derived[LimitProgress]

given ResponseEncoder[ActivityImportReport] =
  ResponseEncoder.derived[ActivityImportReport]

given ResponseEncoder[SaveUpPoint]         = ResponseEncoder.derived[SaveUpPoint]
given ResponseEncoder[SaveUpOverview]      = ResponseEncoder.derived[SaveUpOverview]
given ResponseEncoder[GoalProgress]        = ResponseEncoder.derived[GoalProgress]
given ResponseEncoder[FireYear]            = ResponseEncoder.derived[FireYear]
given ResponseEncoder[FirePercentiles]     = ResponseEncoder.derived[FirePercentiles]
given ResponseEncoder[FireResult]          = ResponseEncoder.derived[FireResult]
given ResponseEncoder[LoanInstallment]     = ResponseEncoder.derived[LoanInstallment]
given ResponseEncoder[UpcomingLoanPayment] = ResponseEncoder.derived[UpcomingLoanPayment]
given ResponseEncoder[LoanSchedule]        = ResponseEncoder.derived[LoanSchedule]
given ResponseEncoder[NetWorthLine]        = ResponseEncoder.derived[NetWorthLine]
given ResponseEncoder[NetWorth]            = ResponseEncoder.derived[NetWorth]
given ResponseEncoder[NetWorthPoint]       = ResponseEncoder.derived[NetWorthPoint]
given ResponseEncoder[WatchedAsset]        = ResponseEncoder.derived[WatchedAsset]
given ResponseEncoder[VentureMetrics]      = ResponseEncoder.derived[VentureMetrics]
given ResponseEncoder[VentureOverview]     = ResponseEncoder.derived[VentureOverview]

given ResponseEncoder[VentureEventOutcome] =
  ResponseEncoder.derived[VentureEventOutcome]

given ResponseEncoder[VentureDetails] = ResponseEncoder.derived[VentureDetails]
