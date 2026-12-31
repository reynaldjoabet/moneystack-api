package moneystack.http.error

import moneystack.model.error.PortfolioError
import resourceserver.http.error.ApiError

/**
  * How the portfolio routes answer an error.
  */
object PortfolioApiError {

  /**
    * No `case _`: a new error does not compile until it has an answer. None of them hold anything
    * internal.
    */
  def of(portfolioError: PortfolioError): ApiError = {
    import PortfolioError.*
    portfolioError match {
      case AccountNotFound(_) | AssetNotFound(_) | ActivityNotFound(_) | GoalNotFound(_) |
          LimitNotFound(_) | AltAssetNotFound(_) | LiabilityNotFound(_) | LoanPaymentNotFound(_) |
          VenturePlatformNotFound(_) | VentureDealNotFound(_) | VentureEventNotFound(_) |
          PriceAlertNotFound(_) =>
        ApiError.NotFound(portfolioError.toString)
      case DuplicateSymbol(_) | InsufficientQuantity(_, _, _, _) | TooManyAssets |
          TooManyPriceSources | TooManyPriceAlerts | ImpossibleVentureEvents(_) =>
        ApiError.Conflict(portfolioError.toString)
      case ImportFailed(errors) => ApiError.BadRequest(errors.mkString("; "))
      case InvalidActivity(_) | CurrencyMismatch(_, _) | MissingFxRate(_, _) | WrongTracking(_, _) |
          InvalidPeriod(_, _) | InvalidTargets(_) | InvalidInput(_) =>
        ApiError.BadRequest(portfolioError.toString)
    }
  }

}
