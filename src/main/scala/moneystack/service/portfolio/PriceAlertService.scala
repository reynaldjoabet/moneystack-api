package moneystack.service.portfolio

import java.util.UUID

import zio.*

import moneystack.http.request.portfolio.NewPriceAlert
import moneystack.model.error.PortfolioError
import moneystack.model.portfolio.*
import moneystack.repository.portfolio.{MarketRepository, PriceAlertRepository}
import resourceserver.model.jose.Subject

/**
  * The prices that users want to hear of. The worker in `service/notification` tells them.
  */
final class PriceAlertService(
    marketRepository: MarketRepository,
    priceAlertRepository: PriceAlertRepository
) {

  def list(owner: Subject): UIO[List[PriceAlert]] = priceAlertRepository.list(owner)

  def create(owner: Subject, newPriceAlert: NewPriceAlert): IO[PortfolioError, PriceAlert] =
    for {
      _ <- check(
             newPriceAlert.price > 0 && newPriceAlert.price.bigDecimal.stripTrailingZeros.scale <= 10,
             PortfolioError.InvalidInput("price should be positive, with 10 decimals at most")
           )
      assets     <- marketRepository.assetsById(owner, List(newPriceAlert.assetId))
      _          <- check(assets.nonEmpty, PortfolioError.AssetNotFound(newPriceAlert.assetId))
      now        <- Clock.instant
      id         <- ZIO.succeed(PriceAlertId.assume(UUID.randomUUID()))
      priceAlert <- priceAlertRepository
                      .create(
                        owner,
                        PriceAlert(
                          id,
                          newPriceAlert.assetId,
                          newPriceAlert.direction,
                          newPriceAlert.price,
                          now,
                          None
                        )
                      )
                      .someOrFail(PortfolioError.TooManyPriceAlerts)
    } yield priceAlert

  def delete(owner: Subject, priceAlertId: PriceAlertId): IO[PortfolioError, Unit] =
    priceAlertRepository
      .delete(owner, priceAlertId)
      .flatMap(check(_, PortfolioError.PriceAlertNotFound(priceAlertId)))

  private def check(ok: Boolean, error: PortfolioError): IO[PortfolioError, Unit] =
    ZIO.fail(error).unless(ok).unit

}

object PriceAlertService {

  val layer: URLayer[MarketRepository & PriceAlertRepository, PriceAlertService] =
    ZLayer.derive[PriceAlertService]

}
