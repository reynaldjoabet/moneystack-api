package moneystack.http.routes.portfolio

import java.util.UUID

import zio.*
import zio.http.*

import moneystack.http.request.{QueryReader, SetActiveRequest}
import moneystack.http.request.portfolio.{given, *}
import moneystack.http.request.ImportFxRatesRequest
import moneystack.http.request.JsonBodyReader
import moneystack.http.response.portfolio.given
import moneystack.http.response.JsonResponse
import moneystack.model.portfolio.*
import moneystack.service.portfolio.{PortfolioService, PriceAlertService}
import resourceserver.model.token.AccessTokenClaims

/**
  * Investment accounts, instrument catalogue, watchlists, price sources, price alerts, and shared
  * market data endpoints.
  */
private[portfolio] final class PortfolioMarketRoutes(
    portfolio: PortfolioService,
    priceAlerts: PriceAlertService
) {

  import portfolioHandlerSupport.*

  private val accounts = Routes(
    Method.GET / "portfolio" / "accounts" -> handler((_: Request) =>
      withUser(user => portfolio.accounts(user).map(JsonResponse.ok(_)))
    ),
    Method.POST / "portfolio" / "accounts" -> handler((req: Request) =>
      withUser(user =>
        JsonBodyReader
          .read[CreateInvestmentAccountRequest](req)
          .flatMap(createInvestmentAccountRequest =>
            portfolio.createAccount(user, createInvestmentAccountRequest.toNewInvestmentAccount)
          )
          .map(JsonResponse.created(_))
      )
    ),
    Method.POST / "portfolio" / "accounts" / uuid("id") / "active" -> handler(
      (id: UUID, req: Request) =>
        withUser(user =>
          JsonBodyReader
            .read[SetActiveRequest](req)
            .flatMap(setActiveRequest =>
              portfolio
                .setAccountActive(user, InvestmentAccountId.assume(id), setActiveRequest.active)
                .map(orNotFound)
            )
        )
    ),
    Method.PUT / "portfolio" / "accounts" / uuid("id") / "balances" -> handler(
      (id: UUID, req: Request) =>
        withJsonBody[RecordAccountBalanceRequest, BalanceSnapshot](req)(
          (user, recordAccountBalanceRequest) =>
            portfolio.recordBalance(
              user,
              BalanceSnapshot(
                InvestmentAccountId.assume(id),
                recordAccountBalanceRequest.date,
                recordAccountBalanceRequest.balance,
                recordAccountBalanceRequest.invested.getOrElse(BigDecimal(0))
              )
            )
        )
    )
  )

  private val catalogue = Routes(
    Method.GET / "portfolio" / "assets" -> handler((req: Request) =>
      withUser(user =>
        for {
          after       <- QueryReader.optional(req, "after")(Symbol.either)
          limit       <- QueryReader.limit(req)
          foundAssets <- portfolio.assets(user, after, limit)
        } yield JsonResponse.ok(foundAssets)
      )
    ),
    Method.POST / "portfolio" / "assets" -> handler((req: Request) =>
      withJsonBody[CreateAssetRequest, Asset](req, Status.Created)((user, createAssetRequest) =>
        portfolio.createOwnAsset(user, createAssetRequest.toNewAsset)
      )
    ),
    Method.PUT / "portfolio" / "own-assets" / uuid("id") / "quotes" -> handler(
      (id: UUID, req: Request) =>
        withJsonBody[ImportClosePricesRequest, Map[String, Int]](req)((user, body) =>
          portfolio.addOwnQuotes(user, AssetId.assume(id), body.prices).map(n => Map("saved" -> n))
        )
    ),
    Method.PUT / "portfolio" / "own-assets" / uuid("id") / "classifications" / string(
      "taxonomy"
    ) -> handler((id: UUID, taxonomyText: String, req: Request) =>
      taxonomy(taxonomyText).flatMap(taxonomy =>
        withJsonBody[SetCategoryWeightsRequest, List[Classification]](req)((user, body) =>
          portfolio.classifyOwn(
            user,
            AssetId.assume(id),
            taxonomy,
            body.allocations
          )
        )
      )
    ),
    Method.GET / "portfolio" / "assets" / uuid("id") / "price-source" -> handler(
      (id: UUID, _: Request) =>
        withUser(user => portfolio.priceSource(user, AssetId.assume(id)).map(orNotFound))
    ),
    Method.PUT / "portfolio" / "own-assets" / uuid("id") / "price-source" -> handler(
      (id: UUID, req: Request) =>
        withJsonBody[SetPriceSourceRequest, PriceSource](req)((user, setPriceSourceRequest) =>
          portfolio
            .setOwnPriceSource(user, AssetId.assume(id), setPriceSourceRequest.toSetPriceSource)
        )
    ),
    Method.DELETE / "portfolio" / "own-assets" / uuid("id") / "price-source" -> handler(
      (id: UUID, _: Request) =>
        noContent(user => portfolio.deleteOwnPriceSource(user, AssetId.assume(id)))
    ),
    Method.GET / "portfolio" / "price-alerts" -> handler((_: Request) =>
      withUser(user => priceAlerts.list(user).map(JsonResponse.ok(_)))
    ),
    Method.POST / "portfolio" / "price-alerts" -> handler((req: Request) =>
      withJsonBody[CreatePriceAlertRequest, PriceAlert](req, Status.Created)(
        (user, createPriceAlertRequest) =>
          priceAlerts.create(user, createPriceAlertRequest.toNewPriceAlert)
      )
    ),
    Method.DELETE / "portfolio" / "price-alerts" / uuid("id") -> handler((id: UUID, _: Request) =>
      noContent(user => priceAlerts.delete(user, PriceAlertId.assume(id)))
    ),
    Method.GET / "portfolio" / "watchlist" ->
      handler((_: Request) =>
        withUser(user =>
          QueryReader.today.flatMap(portfolio.watchlist(user, _)).map(JsonResponse.ok(_))
        )
      ),
    Method.PUT / "portfolio" / "watchlist" / uuid("asset") -> handler((id: UUID, _: Request) =>
      noContent(user => portfolio.watch(user, AssetId.assume(id)))
    ),
    Method.DELETE / "portfolio" / "watchlist" / uuid("asset") -> handler((id: UUID, _: Request) =>
      noContent(user => portfolio.unwatch(user, AssetId.assume(id)))
    )
  )

  val sharedRoutes: Routes[AccessTokenClaims, Response] = Routes(
    Method.POST / "portfolio" / "shared-assets" -> handler((req: Request) =>
      withJsonBody[CreateAssetRequest, Asset](req, Status.Created)((_, createAssetRequest) =>
        portfolio.createSharedAsset(createAssetRequest.toNewAsset)
      )
    ),
    Method.PUT / "portfolio" / "assets" / uuid("id") / "classifications" / string("taxonomy") ->
      handler((id: UUID, taxonomyText: String, req: Request) =>
        taxonomy(taxonomyText).flatMap(taxonomy =>
          withJsonBody[SetCategoryWeightsRequest, List[Classification]](req)((_, body) =>
            portfolio
              .classifyShared(
                AssetId.assume(id),
                taxonomy,
                body.allocations
              )
          )
        )
      ),
    Method.PUT / "portfolio" / "assets" / uuid("id") / "price-source" -> handler(
      (id: UUID, req: Request) =>
        withJsonBody[SetPriceSourceRequest, PriceSource](req)((_, setPriceSourceRequest) =>
          portfolio
            .setSharedPriceSource(AssetId.assume(id), setPriceSourceRequest.toSetPriceSource)
        )
    ),
    Method.DELETE / "portfolio" / "assets" / uuid("id") / "price-source" -> handler(
      (id: UUID, _: Request) =>
        noContent(_ => portfolio.deleteSharedPriceSource(AssetId.assume(id)))
    ),
    Method.PUT / "portfolio" / "quotes" -> handler((req: Request) =>
      withJsonBody[ImportQuotesRequest, Map[String, Int]](req)((_, body) =>
        portfolio.addSharedQuotes(body.quotes).map(n => Map("saved" -> n))
      )
    ),
    Method.PUT / "portfolio" / "fx-rates" -> handler((req: Request) =>
      withJsonBody[ImportFxRatesRequest, Map[String, Int]](req)((_, body) =>
        portfolio.addFxRates(body.rates).map(n => Map("saved" -> n))
      )
    )
  )

  val routes: Routes[AccessTokenClaims, Response] = accounts ++ catalogue

}
