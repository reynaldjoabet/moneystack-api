package moneystack.repository.portfolio

import java.time.{Instant, LocalDate}

import moneystack.model.money.CurrencyCode
import moneystack.model.money.FxQuote
import moneystack.model.portfolio.*
import moneystack.model.text.Title
import moneystack.repository.ColumnCodecs
import resourceserver.model.jose.Subject
import com.augustnagro.magnum.pg.SqlArrayCodec
import com.augustnagro.magnum.DbCodec

/**
  * Magnum codecs for the portfolio tables. Rows are read by position, in the order of each class's
  * fields; a limit and a goal are read without their accounts and funding, which live in tables of
  * their own.
  */
object PortfolioColumnCodecs {

  export ColumnCodecs.given
  export com.augustnagro.magnum.pg.PgCodec.given

  given accountId: DbCodec[InvestmentAccountId] =
    ColumnCodecs.uuidOf(InvestmentAccountId.assume, _.value)

  given accountIds: SqlArrayCodec[InvestmentAccountId] =
    ColumnCodecs.uuidArrayOf(InvestmentAccountId.assume, _.value)

  given assetId: DbCodec[AssetId]        = ColumnCodecs.uuidOf(AssetId.assume, _.value)
  given assetIds: SqlArrayCodec[AssetId] = ColumnCodecs.uuidArrayOf(AssetId.assume, _.value)
  given activityId: DbCodec[ActivityId]  = ColumnCodecs.uuidOf(ActivityId.assume, _.value)

  given activityIds: SqlArrayCodec[ActivityId] =
    ColumnCodecs.uuidArrayOf(ActivityId.assume, _.value)

  given targetId: DbCodec[TargetId]       = ColumnCodecs.uuidOf(TargetId.assume, _.value)
  given limitId: DbCodec[LimitId]         = ColumnCodecs.uuidOf(LimitId.assume, _.value)
  given goalId: DbCodec[GoalId]           = ColumnCodecs.uuidOf(GoalId.assume, _.value)
  given altAssetId: DbCodec[AltAssetId]   = ColumnCodecs.uuidOf(AltAssetId.assume, _.value)
  given liabilityId: DbCodec[LiabilityId] = ColumnCodecs.uuidOf(LiabilityId.assume, _.value)

  given loanPaymentId: DbCodec[LoanPaymentId] = ColumnCodecs.uuidOf(LoanPaymentId.assume, _.value)

  given venturePlatformId: DbCodec[VenturePlatformId] =
    ColumnCodecs.uuidOf(VenturePlatformId.assume, _.value)

  given ventureDealId: DbCodec[VentureDealId] = ColumnCodecs.uuidOf(VentureDealId.assume, _.value)

  given ventureEventId: DbCodec[VentureEventId] =
    ColumnCodecs.uuidOf(VentureEventId.assume, _.value)

  given symbol: DbCodec[Symbol] = ColumnCodecs.checked(DbCodec[String], Symbol.either, identity)

  given providerSymbol: DbCodec[ProviderSymbol] =
    ColumnCodecs.checked(DbCodec[String], ProviderSymbol.either, identity)

  given priceProvider: DbCodec[PriceProvider] =
    ColumnCodecs.enumOf(PriceProvider.parse, PriceProvider.render)

  given priceProblem: DbCodec[PriceProblem] =
    ColumnCodecs.enumOf(PriceProblem.parse, PriceProblem.render)

  given priceAlertId: DbCodec[PriceAlertId] = ColumnCodecs.uuidOf(PriceAlertId.assume, _.value)

  given priceAlertDirection: DbCodec[PriceAlertDirection] =
    ColumnCodecs.enumOf(PriceAlertDirection.parse, PriceAlertDirection.render)

  given priceAlert: DbCodec[PriceAlert]     = DbCodec.derived
  given reachedPrice: DbCodec[ReachedPrice] = DbCodec.derived

  given priceSource: DbCodec[PriceSource]   = DbCodec.derived
  given priceRequest: DbCodec[PriceRequest] = DbCodec.derived

  given taxonomy: DbCodec[Taxonomy] =
    ColumnCodecs.checked(DbCodec[String], Taxonomy.either, _.value)

  given accountKind: DbCodec[AccountKind] =
    ColumnCodecs.enumOf(AccountKind.parse, AccountKind.render)

  given tracking: DbCodec[Tracking]   = ColumnCodecs.enumOf(Tracking.parse, Tracking.render)
  given assetKind: DbCodec[AssetKind] = ColumnCodecs.enumOf(AssetKind.parse, AssetKind.render)

  given activityType: DbCodec[ActivityType] =
    ColumnCodecs.enumOf(ActivityType.parse, ActivityType.render)

  given altAssetKind: DbCodec[AltAssetKind] =
    ColumnCodecs.enumOf(AltAssetKind.parse, AltAssetKind.render)

  given vehicleClass: DbCodec[VehicleClass] =
    ColumnCodecs.enumOf(VehicleClass.parse, VehicleClass.render)

  given pace: DbCodec[DepreciationPace] =
    ColumnCodecs.enumOf(DepreciationPace.parse, DepreciationPace.render)

  given liabilityKind: DbCodec[LiabilityKind] =
    ColumnCodecs.enumOf(LiabilityKind.parse, LiabilityKind.render)

  given repayment: DbCodec[Repayment] = ColumnCodecs.enumOf(Repayment.parse, Repayment.render)

  given ventureStructure: DbCodec[VentureStructure] =
    ColumnCodecs.enumOf(VentureStructure.parse, VentureStructure.render)

  given ventureEventKind: DbCodec[VentureEventKind] =
    ColumnCodecs.enumOf(VentureEventKind.parse, VentureEventKind.render)

  given account: DbCodec[InvestmentAccount]       = DbCodec.derived
  given snapshot: DbCodec[BalanceSnapshot]        = DbCodec.derived
  given asset: DbCodec[Asset]                     = DbCodec.derived
  given classification: DbCodec[Classification]   = DbCodec.derived
  given quote: DbCodec[Quote]                     = DbCodec.derived
  given fxQuote: DbCodec[FxQuote]                 = DbCodec.derived
  given activity: DbCodec[Activity]               = DbCodec.derived
  given target: DbCodec[AllocationTarget]         = DbCodec.derived
  given funding: DbCodec[GoalFunding]             = DbCodec.derived
  given altAsset: DbCodec[AltAsset]               = DbCodec.derived
  given altValuation: DbCodec[AltValuation]       = DbCodec.derived
  given liability: DbCodec[Liability]             = DbCodec.derived
  given statement: DbCodec[LiabilityStatement]    = DbCodec.derived
  given loanPayment: DbCodec[LoanPayment]         = DbCodec.derived
  given venturePlatform: DbCodec[VenturePlatform] = DbCodec.derived
  given ventureDeal: DbCodec[VentureDeal]         = DbCodec.derived
  given ventureEvent: DbCodec[VentureEvent]       = DbCodec.derived

  /**
    * A contribution limit as stored: its accounts are in `contribution_limit_accounts`.
    */
  final case class ContributionLimitRow(
      id: LimitId,
      ownerId: Subject,
      name: Title,
      year: Int,
      limitAmount: BigDecimal,
      currency: CurrencyCode,
      startDate: Option[LocalDate],
      endDate: Option[LocalDate]
  ) derives DbCodec {

    def toLimit(accountIds: List[InvestmentAccountId]): ContributionLimit =
      ContributionLimit(
        id,
        ownerId,
        name,
        year,
        limitAmount,
        currency,
        accountIds,
        startDate,
        endDate
      )

  }

  object ContributionLimitRow {

    def of(contributionLimit: ContributionLimit): ContributionLimitRow =
      ContributionLimitRow(
        contributionLimit.id,
        contributionLimit.ownerId,
        contributionLimit.name,
        contributionLimit.year,
        contributionLimit.limitAmount,
        contributionLimit.currency,
        contributionLimit.startDate,
        contributionLimit.endDate
      )

  }

  /**
    * A goal as stored: its funding is in `goal_funding`.
    */
  final case class GoalRow(
      id: GoalId,
      ownerId: Subject,
      name: Title,
      targetAmount: BigDecimal,
      currency: CurrencyCode,
      targetDate: Option[LocalDate],
      monthlyContribution: BigDecimal,
      expectedAnnualReturn: BigDecimal,
      createdAt: Instant
  ) derives DbCodec {

    def toGoal(funding: List[GoalFunding]): Goal =
      Goal(
        id,
        ownerId,
        name,
        targetAmount,
        currency,
        targetDate,
        monthlyContribution,
        expectedAnnualReturn,
        funding,
        createdAt
      )

  }

  object GoalRow {

    def of(goal: Goal): GoalRow =
      GoalRow(
        goal.id,
        goal.ownerId,
        goal.name,
        goal.targetAmount,
        goal.currency,
        goal.targetDate,
        goal.monthlyContribution,
        goal.expectedAnnualReturn,
        goal.createdAt
      )

  }

}
