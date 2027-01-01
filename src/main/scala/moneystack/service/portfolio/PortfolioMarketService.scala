package moneystack.service.portfolio

import java.time.{LocalDate, ZoneOffset}

import zio.*

import moneystack.http.request.portfolio.{CreateAssetRequest, SetPriceSourceRequest}
import moneystack.http.response.portfolio.WatchedAsset
import moneystack.model.error.PortfolioError
import moneystack.model.money.{Bps, FxQuote}
import moneystack.model.portfolio.*
import moneystack.model.Title
import moneystack.repository.portfolio.{MarketRepository, PriceSourceRepository}
import resourceserver.model.jose.Subject
import PortfolioChecks.*

/**
  * Instrument catalogue (own and shared assets), watchlist, classifications, quotes, price sources,
  * and shared portfolio FX rates.
  */
private[portfolio] final class PortfolioMarketService(
    market: MarketRepository,
    priceSources: PriceSourceRepository
) {

  import PortfolioService.*

  def assets(owner: Subject, afterSymbol: Option[Symbol], limit: Int): UIO[List[Asset]] =
    market.assets(owner, afterSymbol, limit)

  def watchlist(owner: Subject, today: LocalDate): UIO[List[WatchedAsset]] =
    for {
      followed <- market.watchlist(owner)
      quotes   <- market.recentQuotes(followed.map((asset, _) => asset.id), today, 2)
    } yield followed.map((a, since) => watched(a, since, quotes))

  def watch(owner: Subject, assetId: AssetId): IO[PortfolioError, Unit] =
    Clock.instant
      .flatMap(market.watch(owner, assetId, _))
      .flatMap(ok => check(ok, PortfolioError.AssetNotFound(assetId)))

  def unwatch(owner: Subject, assetId: AssetId): IO[PortfolioError, Unit] =
    market.unwatch(owner, assetId).flatMap(ok => check(ok, PortfolioError.AssetNotFound(assetId)))

  def createOwnAsset(
      owner: Subject,
      createAssetRequest: CreateAssetRequest
  ): IO[PortfolioError, Asset] =
    newAsset(createAssetRequest, shared = false).flatMap(market.createOwn(owner, _))

  def createSharedAsset(createAssetRequest: CreateAssetRequest): IO[PortfolioError, Asset] =
    newAsset(createAssetRequest, shared = true).flatMap(asset =>
      market.createShared(asset).someOrFail(PortfolioError.DuplicateSymbol(asset.symbol))
    )

  private def newAsset(createAssetRequest: CreateAssetRequest, shared: Boolean): UIO[Asset] =
    (newId <*> Clock.instant).map((id, now) =>
      Asset(
        AssetId.assume(id),
        createAssetRequest.symbol,
        createAssetRequest.name,
        createAssetRequest.kind,
        createAssetRequest.currency,
        now,
        shared
      )
    )

  def classifyShared(
      assetId: AssetId,
      taxonomy: Taxonomy,
      categories: List[(Title, Bps)]
  ): IO[PortfolioError, List[Classification]] =
    allShared(List(assetId)) *> classify(None, assetId, taxonomy, categories)

  def classifyOwn(
      owner: Subject,
      assetId: AssetId,
      taxonomy: Taxonomy,
      categories: List[(Title, Bps)]
  ): IO[PortfolioError, List[Classification]] =
    ownAsset(owner, assetId) *> classify(Some(owner), assetId, taxonomy, categories)

  private def allShared(assetIds: List[AssetId]): IO[PortfolioError, Unit] =
    market
      .sharedAmong(assetIds.distinct)
      .flatMap(sharedAssetIds =>
        ZIO.foreachDiscard(assetIds.find(!sharedAssetIds(_)))(id =>
          ZIO.fail(PortfolioError.AssetNotFound(id))
        )
      )

  private def ownAsset(owner: Subject, assetId: AssetId): IO[PortfolioError, Unit] =
    market.isOwn(owner, assetId).flatMap(check(_, PortfolioError.AssetNotFound(assetId)))

  private def classify(
      owner: Option[Subject],
      assetId: AssetId,
      taxonomy: Taxonomy,
      categories: List[(Title, Bps)]
  ): IO[PortfolioError, List[Classification]] =
    for {
      _ <- check(
             categories.map((_, weightBps) => weightBps.value).sum <= 10_000 && !categories.exists(
               (_, weightBps) => weightBps.value == 0
             ),
             PortfolioError.InvalidTargets(
               "category weights must be positive and total at most 10000 bps"
             )
           )
      _ <- check(
             categories.map((category, _) => category).distinct.size == categories.size,
             PortfolioError.InvalidTargets("each category may appear once")
           )
      classifications =
        categories.map((category, weight) => Classification(assetId, taxonomy, category, weight))
      _ <- market.classify(owner, assetId, taxonomy, classifications)
    } yield classifications

  def addSharedQuotes(quotes: List[Quote]): IO[PortfolioError, Int] =
    allShared(quotes.map(_.assetId)) *> addQuotes(None, quotes)

  def addOwnQuotes(
      owner: Subject,
      assetId: AssetId,
      prices: List[ClosePrice]
  ): IO[PortfolioError, Int] =
    ownAsset(owner, assetId) *> addQuotes(
      Some(owner),
      prices.map(price => Quote(assetId, price.date, price.close))
    )

  private def addQuotes(owner: Option[Subject], quotes: List[Quote]): IO[PortfolioError, Int] =
    for {
      _ <-
        check(
          !quotes.exists(_.close < 0),
          PortfolioError.InvalidInput("prices must not be negative")
        )
      _ <- market.upsertQuotes(owner, quotes)
    } yield quotes.size

  def priceSource(user: Subject, assetId: AssetId): UIO[Option[PriceSource]] =
    market
      .assetsById(user, List(assetId))
      .flatMap(assets => if (assets.isEmpty) ZIO.none else priceSources.find(assetId))

  def setSharedPriceSource(
      assetId: AssetId,
      setPriceSourceRequest: SetPriceSourceRequest
  ): IO[PortfolioError, PriceSource] =
    allShared(List(assetId)) *> checkedPriceSource(assetId, setPriceSourceRequest).tap(
      priceSources.save
    )

  def setOwnPriceSource(
      owner: Subject,
      assetId: AssetId,
      setPriceSourceRequest: SetPriceSourceRequest
  ): IO[PortfolioError, PriceSource] =
    ownAsset(owner, assetId) *> checkedPriceSource(assetId, setPriceSourceRequest).tap(source =>
      priceSources
        .saveOwn(owner, source, MaxPriceSourcesPerUser)
        .flatMap(check(_, PortfolioError.TooManyPriceSources))
    )

  private def checkedPriceSource(
      assetId: AssetId,
      setPriceSourceRequest: SetPriceSourceRequest
  ): IO[PortfolioError, PriceSource] =
    for {
      now     <- Clock.instant
      today    = now.atZone(ZoneOffset.UTC).toLocalDate
      earliest = today.minusYears(MaxPriceYears)
      since    = setPriceSourceRequest.since.getOrElse(today.minusYears(1))
      _       <- check(
             !since.isBefore(earliest) && !since.isAfter(today),
             PortfolioError.InvalidInput(s"since should be between $earliest and $today")
           )
    } yield PriceSource(
      assetId,
      setPriceSourceRequest.provider,
      setPriceSourceRequest.symbol,
      since,
      None,
      None,
      None
    )

  def deleteSharedPriceSource(assetId: AssetId): IO[PortfolioError, Unit] =
    allShared(List(assetId)) *> deletePriceSource(None, assetId)

  def deleteOwnPriceSource(owner: Subject, assetId: AssetId): IO[PortfolioError, Unit] =
    ownAsset(owner, assetId) *> deletePriceSource(Some(owner), assetId)

  private def deletePriceSource(
      owner: Option[Subject],
      assetId: AssetId
  ): IO[PortfolioError, Unit] =
    priceSources.delete(owner, assetId).flatMap(check(_, PortfolioError.AssetNotFound(assetId)))

  def addFxRates(fxQuotes: List[FxQuote]): IO[PortfolioError, Int] =
    check(
      !fxQuotes.exists(rate => rate.from == rate.to || rate.rate <= 0),
      PortfolioError.InvalidInput("rates need two different currencies and a positive rate")
    ) *> market.upsertFxRates(fxQuotes).as(fxQuotes.size)

}
