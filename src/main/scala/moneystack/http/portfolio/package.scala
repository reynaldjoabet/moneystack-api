package moneystack.http.portfolio

import java.time.{LocalDate, YearMonth}

import zio.json.*

import moneystack.http.JsonBody
import moneystack.model.money.Bps
import moneystack.model.portfolio.*
import moneystack.model.text.Title
import moneystack.model.EnumCodec
import io.github.iltotore.iron.zioJson.given

// ---- enums ----
given JsonCodec[AccountKind]      = EnumCodec(AccountKind.render, AccountKind.parse)
given JsonCodec[Tracking]         = EnumCodec(Tracking.render, Tracking.parse)
given JsonCodec[AssetKind]        = EnumCodec(AssetKind.render, AssetKind.parse)
given JsonCodec[PriceProvider]    = EnumCodec(PriceProvider.render, PriceProvider.parse)
given JsonCodec[PriceProblem]     = EnumCodec(PriceProblem.render, PriceProblem.parse)
given JsonCodec[ActivityType]     = EnumCodec(ActivityType.render, ActivityType.parse)
given JsonCodec[AltAssetKind]     = EnumCodec(AltAssetKind.render, AltAssetKind.parse)
given JsonCodec[VehicleClass]     = EnumCodec(VehicleClass.render, VehicleClass.parse)
given JsonCodec[DepreciationPace] = EnumCodec(DepreciationPace.render, DepreciationPace.parse)
given JsonCodec[LiabilityKind]    = EnumCodec(LiabilityKind.render, LiabilityKind.parse)
given JsonCodec[Repayment]        = EnumCodec(Repayment.render, Repayment.parse)
given JsonCodec[RebalanceMode]    = EnumCodec(RebalanceMode.render, RebalanceMode.parse)

given JsonCodec[VentureStructure] = EnumCodec(VentureStructure.render, VentureStructure.parse)
given JsonCodec[VentureEventKind] = EnumCodec(VentureEventKind.render, VentureEventKind.parse)
given JsonCodec[VentureStatus]    = EnumCodec(VentureStatus.render, VentureStatus.parse)

// ---- entities ----
given JsonEncoder[InvestmentAccount] = DeriveJsonEncoder.gen[InvestmentAccount]
given JsonCodec[BalanceSnapshot]     = DeriveJsonCodec.gen[BalanceSnapshot]
given JsonEncoder[Asset]             = DeriveJsonEncoder.gen[Asset]

given JsonCodec[PriceAlertDirection] =
  EnumCodec(PriceAlertDirection.render, PriceAlertDirection.parse)

given JsonEncoder[PriceAlert] = DeriveJsonEncoder.gen[PriceAlert]

given JsonDecoder[PortfolioApi.NewPriceAlert] = DeriveJsonDecoder.gen[PortfolioApi.NewPriceAlert]

given JsonEncoder[PriceSource]       = DeriveJsonEncoder.gen[PriceSource]
given JsonEncoder[Classification]    = DeriveJsonEncoder.gen[Classification]
given JsonCodec[Quote]               = DeriveJsonCodec.gen[Quote]
given JsonEncoder[Activity]          = DeriveJsonEncoder.gen[Activity]
given JsonEncoder[AllocationTarget]  = DeriveJsonEncoder.gen[AllocationTarget]
given JsonEncoder[ContributionLimit] = DeriveJsonEncoder.gen[ContributionLimit]
given JsonCodec[GoalFunding]         = DeriveJsonCodec.gen[GoalFunding]
given JsonEncoder[Goal]              = DeriveJsonEncoder.gen[Goal]
given JsonEncoder[AltAsset]          = DeriveJsonEncoder.gen[AltAsset]
given JsonCodec[AltValuation]        = DeriveJsonCodec.gen[AltValuation]
given JsonEncoder[Liability]         = DeriveJsonEncoder.gen[Liability]
given JsonCodec[LiabilityStatement]  = DeriveJsonCodec.gen[LiabilityStatement]
given JsonEncoder[LoanPayment]       = DeriveJsonEncoder.gen[LoanPayment]

given JsonEncoder[VenturePlatform] = DeriveJsonEncoder.gen[VenturePlatform]
given JsonEncoder[VentureDeal]     = DeriveJsonEncoder.gen[VentureDeal]
given JsonEncoder[VentureEvent]    = DeriveJsonEncoder.gen[VentureEvent]

// ---- read models ----
given JsonEncoder[HoldingView]           = DeriveJsonEncoder.gen[HoldingView]
given JsonEncoder[PortfolioApi.Holdings] = DeriveJsonEncoder.gen[PortfolioApi.Holdings]
given JsonEncoder[DailyValue]            = DeriveJsonEncoder.gen[DailyValue]
given JsonEncoder[Returns]               = DeriveJsonEncoder.gen[Returns]
given JsonEncoder[ReturnPoint]           = DeriveJsonEncoder.gen[ReturnPoint]

given JsonEncoder[PortfolioApi.PerformanceReport] =
  DeriveJsonEncoder.gen[PortfolioApi.PerformanceReport]

private final case class Gain(realized: BigDecimal, realizedBase: BigDecimal) derives JsonEncoder

given JsonEncoder[Disposal] =
  JsonBody.withFields(DeriveJsonEncoder.gen[Disposal], d => Gain(d.realized, d.realizedBase))

given JsonEncoder[PortfolioApi.RealizedReport] =
  DeriveJsonEncoder.gen[PortfolioApi.RealizedReport]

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

given JsonEncoder[PortfolioApi.ActivityImportReport] =
  DeriveJsonEncoder.gen[PortfolioApi.ActivityImportReport]

given JsonEncoder[SaveUpPoint]          = DeriveJsonEncoder.gen[SaveUpPoint]
given JsonEncoder[SaveUpOverview]       = DeriveJsonEncoder.gen[SaveUpOverview]
given JsonEncoder[GoalApi.GoalProgress] = DeriveJsonEncoder.gen[GoalApi.GoalProgress]
given JsonEncoder[FireYear]             = DeriveJsonEncoder.gen[FireYear]
given JsonEncoder[FirePercentiles]      = DeriveJsonEncoder.gen[FirePercentiles]
given JsonEncoder[FireResult]           = DeriveJsonEncoder.gen[FireResult]

given JsonEncoder[LoanInstallment]           = DeriveJsonEncoder.gen[LoanInstallment]
given JsonEncoder[UpcomingLoanPayment]       = DeriveJsonEncoder.gen[UpcomingLoanPayment]
given JsonEncoder[NetWorthApi.LoanSchedule]  = DeriveJsonEncoder.gen[NetWorthApi.LoanSchedule]
given JsonEncoder[NetWorthApi.NetWorthLine]  = DeriveJsonEncoder.gen[NetWorthApi.NetWorthLine]
given JsonEncoder[NetWorthApi.NetWorth]      = DeriveJsonEncoder.gen[NetWorthApi.NetWorth]
given JsonEncoder[NetWorthApi.NetWorthPoint] = DeriveJsonEncoder.gen[NetWorthApi.NetWorthPoint]

given JsonEncoder[PortfolioApi.WatchedAsset] = DeriveJsonEncoder.gen[PortfolioApi.WatchedAsset]

given JsonEncoder[VentureApi.VentureMetrics]  = DeriveJsonEncoder.gen[VentureApi.VentureMetrics]
given JsonEncoder[VentureApi.VentureOverview] = DeriveJsonEncoder.gen[VentureApi.VentureOverview]

given JsonEncoder[VentureApi.VentureEventOutcome] =
  DeriveJsonEncoder.gen[VentureApi.VentureEventOutcome]

given JsonEncoder[VentureApi.VentureDetails] = DeriveJsonEncoder.gen[VentureApi.VentureDetails]

// ---- request bodies ----
given JsonDecoder[PortfolioApi.NewInvestmentAccount] =
  DeriveJsonDecoder.gen[PortfolioApi.NewInvestmentAccount]

given JsonDecoder[PortfolioApi.NewAsset] = DeriveJsonDecoder.gen[PortfolioApi.NewAsset]

given JsonDecoder[PortfolioApi.NewPriceSource] =
  DeriveJsonDecoder.gen[PortfolioApi.NewPriceSource]

given JsonDecoder[PortfolioApi.ClosePrice]    = DeriveJsonDecoder.gen[PortfolioApi.ClosePrice]
given JsonDecoder[PortfolioApi.NewActivity]   = DeriveJsonDecoder.gen[PortfolioApi.NewActivity]
given JsonDecoder[PortfolioApi.NewLimit]      = DeriveJsonDecoder.gen[PortfolioApi.NewLimit]
given JsonDecoder[GoalApi.NewGoal]            = DeriveJsonDecoder.gen[GoalApi.NewGoal]
given JsonDecoder[SaveUpInput]                = DeriveJsonDecoder.gen[SaveUpInput]
given JsonDecoder[NetWorthApi.NewAltAsset]    = DeriveJsonDecoder.gen[NetWorthApi.NewAltAsset]
given JsonDecoder[NetWorthApi.NewLiability]   = DeriveJsonDecoder.gen[NetWorthApi.NewLiability]
given JsonDecoder[NetWorthApi.NewLoanPayment] = DeriveJsonDecoder.gen[NetWorthApi.NewLoanPayment]

given JsonDecoder[VentureApi.NewVenturePlatform] =
  DeriveJsonDecoder.gen[VentureApi.NewVenturePlatform]

given JsonDecoder[VentureApi.NewVentureDeal]  = DeriveJsonDecoder.gen[VentureApi.NewVentureDeal]
given JsonDecoder[VentureApi.NewVentureEvent] = DeriveJsonDecoder.gen[VentureApi.NewVentureEvent]

final case class BalanceBody(date: LocalDate, balance: BigDecimal, invested: Option[BigDecimal])
given JsonDecoder[BalanceBody] = DeriveJsonDecoder.gen[BalanceBody]

final case class CategoryWeight(category: Title, weightBps: Bps)
given JsonDecoder[CategoryWeight] = DeriveJsonDecoder.gen[CategoryWeight]

final case class ValuationBody(date: LocalDate, value: BigDecimal, source: Option[Title])
given JsonDecoder[ValuationBody] = DeriveJsonDecoder.gen[ValuationBody]

final case class StatementBody(date: LocalDate, balance: BigDecimal)
given JsonDecoder[StatementBody] = DeriveJsonDecoder.gen[StatementBody]

/**
  * FIRE inputs with defaults: 7% return, 15% volatility, 2.5% inflation, 4% withdrawal, age 90,
  * 1000 runs.
  */
final case class FireBody(
    currentPortfolio: BigDecimal,
    annualExpenses: BigDecimal,
    annualSavings: BigDecimal,
    currentAge: Int,
    expectedReturn: Option[BigDecimal],
    returnVolatility: Option[BigDecimal],
    inflation: Option[BigDecimal],
    withdrawalRate: Option[BigDecimal],
    retirementAge: Option[Int],
    horizonAge: Option[Int],
    simulations: Option[Int],
    seed: Option[Long]
) {

  def input: FireInput = FireInput(
    currentPortfolio,
    annualExpenses,
    annualSavings,
    expectedReturn.getOrElse(BigDecimal("0.07")),
    returnVolatility.getOrElse(BigDecimal("0.15")),
    inflation.getOrElse(BigDecimal("0.025")),
    withdrawalRate.getOrElse(BigDecimal("0.04")),
    currentAge,
    retirementAge,
    horizonAge.getOrElse(90),
    simulations.getOrElse(1000),
    seed.getOrElse(42L)
  )

}

given JsonDecoder[FireBody] = DeriveJsonDecoder.gen[FireBody]
