package moneystack.http.response.portfolio

import java.time.YearMonth

import zio.json.*

import moneystack.http.JsonBody
import moneystack.model.portfolio.*
import io.github.iltotore.iron.zioJson.given

// ---- entities ----
given JsonEncoder[InvestmentAccount]  = DeriveJsonEncoder.gen[InvestmentAccount]
given JsonEncoder[BalanceSnapshot]    = DeriveJsonEncoder.gen[BalanceSnapshot]
given JsonEncoder[Asset]              = DeriveJsonEncoder.gen[Asset]
given JsonEncoder[PriceAlert]         = DeriveJsonEncoder.gen[PriceAlert]
given JsonEncoder[PriceSource]        = DeriveJsonEncoder.gen[PriceSource]
given JsonEncoder[Classification]     = DeriveJsonEncoder.gen[Classification]
given JsonEncoder[Quote]              = DeriveJsonEncoder.gen[Quote]
given JsonEncoder[Activity]           = DeriveJsonEncoder.gen[Activity]
given JsonEncoder[AllocationTarget]   = DeriveJsonEncoder.gen[AllocationTarget]
given JsonEncoder[ContributionLimit]  = DeriveJsonEncoder.gen[ContributionLimit]
given JsonEncoder[GoalFunding]        = DeriveJsonEncoder.gen[GoalFunding]
given JsonEncoder[Goal]               = DeriveJsonEncoder.gen[Goal]
given JsonEncoder[AltAsset]           = DeriveJsonEncoder.gen[AltAsset]
given JsonEncoder[AltValuation]       = DeriveJsonEncoder.gen[AltValuation]
given JsonEncoder[Liability]          = DeriveJsonEncoder.gen[Liability]
given JsonEncoder[LiabilityStatement] = DeriveJsonEncoder.gen[LiabilityStatement]
given JsonEncoder[LoanPayment]        = DeriveJsonEncoder.gen[LoanPayment]
given JsonEncoder[VenturePlatform]    = DeriveJsonEncoder.gen[VenturePlatform]
given JsonEncoder[VentureDeal]        = DeriveJsonEncoder.gen[VentureDeal]
given JsonEncoder[VentureEvent]       = DeriveJsonEncoder.gen[VentureEvent]

// ---- read models ----
given JsonEncoder[HoldingView] = DeriveJsonEncoder.gen[HoldingView]
given JsonEncoder[Holdings]    = DeriveJsonEncoder.gen[Holdings]
given JsonEncoder[DailyValue]  = DeriveJsonEncoder.gen[DailyValue]
given JsonEncoder[Returns]     = DeriveJsonEncoder.gen[Returns]
given JsonEncoder[ReturnPoint] = DeriveJsonEncoder.gen[ReturnPoint]

given JsonEncoder[PerformanceReport] =
  DeriveJsonEncoder.gen[PerformanceReport]

private final case class Gain(realized: BigDecimal, realizedBase: BigDecimal) derives JsonEncoder

given JsonEncoder[Disposal] =
  JsonBody.withFields(DeriveJsonEncoder.gen[Disposal], d => Gain(d.realized, d.realizedBase))

given JsonEncoder[RealizedReport] =
  DeriveJsonEncoder.gen[RealizedReport]

private final case class MonthAmount(month: YearMonth, amount: BigDecimal) derives JsonEncoder

private final case class AssetAmount(assetId: AssetId, amount: BigDecimal) derives JsonEncoder

given JsonEncoder[IncomeSummary] = {
  given JsonEncoder[(YearMonth, BigDecimal)] =
    JsonEncoder[MonthAmount].contramap(MonthAmount(_, _))
  given JsonEncoder[(AssetId, BigDecimal)] = JsonEncoder[AssetAmount].contramap(AssetAmount(_, _))
  DeriveJsonEncoder.gen[IncomeSummary]
}

given JsonEncoder[Slice]          = DeriveJsonEncoder.gen[Slice]
given JsonEncoder[CategoryDrift]  = DeriveJsonEncoder.gen[CategoryDrift]
given JsonEncoder[RebalanceTrade] = DeriveJsonEncoder.gen[RebalanceTrade]
given JsonEncoder[LimitProgress]  = DeriveJsonEncoder.gen[LimitProgress]

given JsonEncoder[ActivityImportReport] =
  DeriveJsonEncoder.gen[ActivityImportReport]

given JsonEncoder[SaveUpPoint]         = DeriveJsonEncoder.gen[SaveUpPoint]
given JsonEncoder[SaveUpOverview]      = DeriveJsonEncoder.gen[SaveUpOverview]
given JsonEncoder[GoalProgress]        = DeriveJsonEncoder.gen[GoalProgress]
given JsonEncoder[FireYear]            = DeriveJsonEncoder.gen[FireYear]
given JsonEncoder[FirePercentiles]     = DeriveJsonEncoder.gen[FirePercentiles]
given JsonEncoder[FireResult]          = DeriveJsonEncoder.gen[FireResult]
given JsonEncoder[LoanInstallment]     = DeriveJsonEncoder.gen[LoanInstallment]
given JsonEncoder[UpcomingLoanPayment] = DeriveJsonEncoder.gen[UpcomingLoanPayment]
given JsonEncoder[LoanSchedule]        = DeriveJsonEncoder.gen[LoanSchedule]
given JsonEncoder[NetWorthLine]        = DeriveJsonEncoder.gen[NetWorthLine]
given JsonEncoder[NetWorth]            = DeriveJsonEncoder.gen[NetWorth]
given JsonEncoder[NetWorthPoint]       = DeriveJsonEncoder.gen[NetWorthPoint]
given JsonEncoder[WatchedAsset]        = DeriveJsonEncoder.gen[WatchedAsset]
given JsonEncoder[VentureMetrics]      = DeriveJsonEncoder.gen[VentureMetrics]
given JsonEncoder[VentureOverview]     = DeriveJsonEncoder.gen[VentureOverview]

given JsonEncoder[VentureEventOutcome] =
  DeriveJsonEncoder.gen[VentureEventOutcome]

given JsonEncoder[VentureDetails] = DeriveJsonEncoder.gen[VentureDetails]
