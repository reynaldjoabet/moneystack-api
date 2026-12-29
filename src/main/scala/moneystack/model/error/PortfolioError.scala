package moneystack.model.error

import java.time.LocalDate

import moneystack.model.money.CurrencyCode
import moneystack.model.portfolio.*

enum PortfolioError derives CanEqual {

  case AccountNotFound(id: InvestmentAccountId)
  case AssetNotFound(id: AssetId)
  case DuplicateSymbol(symbol: Symbol)
  case ActivityNotFound(id: ActivityId)
  case InvalidActivity(reason: String)

  case InsufficientQuantity(
      symbol: Symbol,
      held: BigDecimal,
      requested: BigDecimal,
      date: LocalDate
  )

  case CurrencyMismatch(expected: CurrencyCode, got: CurrencyCode)
  case MissingFxRate(from: CurrencyCode, to: CurrencyCode)
  case WrongTracking(id: InvestmentAccountId, expected: String)
  case InvalidPeriod(from: LocalDate, to: LocalDate)
  case InvalidTargets(reason: String)
  case GoalNotFound(id: GoalId)
  case LimitNotFound(id: LimitId)
  case AltAssetNotFound(id: AltAssetId)
  case LiabilityNotFound(id: LiabilityId)
  case LoanPaymentNotFound(id: LoanPaymentId)
  case VenturePlatformNotFound(id: VenturePlatformId)
  case VentureDealNotFound(id: VentureDealId)
  case VentureEventNotFound(id: VentureEventId)

  /**
    * The events of a deal could not have happened together.
    */
  case ImpossibleVentureEvents(reason: String)

  case InvalidInput(reason: String)
  case ImportFailed(errors: List[String])

  /**
    * The user has as many assets of their own as one may.
    */
  case TooManyAssets

  /**
    * The prices of as many of the user's own assets are loaded as one may have.
    */
  case TooManyPriceSources
  case PriceAlertNotFound(id: PriceAlertId)
  case TooManyPriceAlerts

}
