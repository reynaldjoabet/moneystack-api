package moneystack.repository.codecs.portfolio

import moneystack.model.portfolio.*
import moneystack.model.JsonCodecs
import moneystack.repository.codecs.{checked, enumOf, rowsAsJson, uuidArrayOf, uuidOf, given}
import com.augustnagro.magnum.pg.SqlArrayCodec
import com.augustnagro.magnum.DbCodec

// Magnum codecs for the portfolio tables. Rows are read by position, in the order of each class's
// fields; the funding of a goal, which lives in a table of its own, is read as JSON.

given accountId: DbCodec[InvestmentAccountId] =
  uuidOf(InvestmentAccountId.assume, _.value)

given accountIds: SqlArrayCodec[InvestmentAccountId] =
  uuidArrayOf(InvestmentAccountId.assume, _.value)

given assetId: DbCodec[AssetId]        = uuidOf(AssetId.assume, _.value)
given assetIds: SqlArrayCodec[AssetId] = uuidArrayOf(AssetId.assume, _.value)
given activityId: DbCodec[ActivityId]  = uuidOf(ActivityId.assume, _.value)

given activityIds: SqlArrayCodec[ActivityId] =
  uuidArrayOf(ActivityId.assume, _.value)

given targetId: DbCodec[TargetId]       = uuidOf(TargetId.assume, _.value)
given limitId: DbCodec[LimitId]         = uuidOf(LimitId.assume, _.value)
given goalId: DbCodec[GoalId]           = uuidOf(GoalId.assume, _.value)
given altAssetId: DbCodec[AltAssetId]   = uuidOf(AltAssetId.assume, _.value)
given liabilityId: DbCodec[LiabilityId] = uuidOf(LiabilityId.assume, _.value)

given loanPaymentId: DbCodec[LoanPaymentId] = uuidOf(LoanPaymentId.assume, _.value)

given venturePlatformId: DbCodec[VenturePlatformId] =
  uuidOf(VenturePlatformId.assume, _.value)

given ventureDealId: DbCodec[VentureDealId] = uuidOf(VentureDealId.assume, _.value)

given ventureEventId: DbCodec[VentureEventId] =
  uuidOf(VentureEventId.assume, _.value)

given symbol: DbCodec[Symbol] = checked(DbCodec[String], Symbol.either, identity)

given providerSymbol: DbCodec[ProviderSymbol] =
  checked(DbCodec[String], ProviderSymbol.either, identity)

given priceProvider: DbCodec[PriceProvider] =
  enumOf(PriceProvider.parse, PriceProvider.render)

given priceProblem: DbCodec[PriceProblem] =
  enumOf(PriceProblem.parse, PriceProblem.render)

given priceAlertId: DbCodec[PriceAlertId] = uuidOf(PriceAlertId.assume, _.value)

given priceAlertDirection: DbCodec[PriceAlertDirection] =
  enumOf(PriceAlertDirection.parse, PriceAlertDirection.render)

given priceAlert: DbCodec[PriceAlert]     = DbCodec.derived
given reachedPrice: DbCodec[ReachedPrice] = DbCodec.derived

given priceSource: DbCodec[PriceSource]   = DbCodec.derived
given priceRequest: DbCodec[PriceRequest] = DbCodec.derived

given taxonomy: DbCodec[Taxonomy] =
  checked(DbCodec[String], Taxonomy.either, _.value)

given accountKind: DbCodec[AccountKind] =
  enumOf(AccountKind.parse, AccountKind.render)

given tracking: DbCodec[Tracking]   = enumOf(Tracking.parse, Tracking.render)
given assetKind: DbCodec[AssetKind] = enumOf(AssetKind.parse, AssetKind.render)

given activityType: DbCodec[ActivityType] =
  enumOf(ActivityType.parse, ActivityType.render)

given altAssetKind: DbCodec[AltAssetKind] =
  enumOf(AltAssetKind.parse, AltAssetKind.render)

given vehicleClass: DbCodec[VehicleClass] =
  enumOf(VehicleClass.parse, VehicleClass.render)

given pace: DbCodec[DepreciationPace] =
  enumOf(DepreciationPace.parse, DepreciationPace.render)

given liabilityKind: DbCodec[LiabilityKind] =
  enumOf(LiabilityKind.parse, LiabilityKind.render)

given repayment: DbCodec[Repayment] = enumOf(Repayment.parse, Repayment.render)

given ventureStructure: DbCodec[VentureStructure] =
  enumOf(VentureStructure.parse, VentureStructure.render)

given ventureEventKind: DbCodec[VentureEventKind] =
  enumOf(VentureEventKind.parse, VentureEventKind.render)

given account: DbCodec[InvestmentAccount]       = DbCodec.derived
given snapshot: DbCodec[BalanceSnapshot]        = DbCodec.derived
given asset: DbCodec[Asset]                     = DbCodec.derived
given classification: DbCodec[Classification]   = DbCodec.derived
given quote: DbCodec[Quote]                     = DbCodec.derived
given activity: DbCodec[Activity]               = DbCodec.derived
given target: DbCodec[AllocationTarget]         = DbCodec.derived
given limit: DbCodec[ContributionLimit]         = DbCodec.derived
given altAsset: DbCodec[AltAsset]               = DbCodec.derived
given altValuation: DbCodec[AltValuation]       = DbCodec.derived
given liability: DbCodec[Liability]             = DbCodec.derived
given statement: DbCodec[LiabilityStatement]    = DbCodec.derived
given loanPayment: DbCodec[LoanPayment]         = DbCodec.derived
given venturePlatform: DbCodec[VenturePlatform] = DbCodec.derived
given ventureDeal: DbCodec[VentureDeal]         = DbCodec.derived
given ventureEvent: DbCodec[VentureEvent]       = DbCodec.derived

given funding: DbCodec[List[GoalFunding]] = {
  import io.github.iltotore.iron.jsoniter.given
  rowsAsJson(JsonCodecs.stored[List[GoalFunding]])
}

given goal: DbCodec[Goal] = DbCodec.derived
