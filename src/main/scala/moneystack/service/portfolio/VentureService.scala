package moneystack.service.portfolio

import java.time.LocalDate

import zio.*

import moneystack.http.request.portfolio.{
  CreateVentureDealRequest,
  CreateVentureEventRequest,
  CreateVenturePlatformRequest
}
import moneystack.model.error.PortfolioError
import moneystack.model.money.Bps
import moneystack.model.portfolio.*
import moneystack.repository.portfolio.VentureRepository
import resourceserver.model.jose.Subject
import PortfolioChecks.*

/**
  * Private investments: what was paid in and out, what they are worth, and how they did.
  */
final class VentureService(ventureRepository: VentureRepository) {

  import VentureService.*

  def platforms(owner: Subject): UIO[List[VenturePlatform]] = ventureRepository.platforms(owner)

  def createPlatform(
      owner: Subject,
      createVenturePlatformRequest: CreateVenturePlatformRequest
  ): IO[PortfolioError, VenturePlatform] =
    for {
      _ <- checkFees(
             createVenturePlatformRequest.entryFeeBps,
             createVenturePlatformRequest.managementFeeBps,
             createVenturePlatformRequest.carryBps,
             createVenturePlatformRequest.hurdleBps
           )
      id              <- newId
      now             <- Clock.instant
      venturePlatform <-
        ventureRepository.createPlatform(
          VenturePlatform(
            VenturePlatformId.assume(id),
            owner,
            createVenturePlatformRequest.name,
            createVenturePlatformRequest.entryFeeBps.getOrElse(NoFee),
            createVenturePlatformRequest.managementFeeBps.getOrElse(NoFee),
            createVenturePlatformRequest.carryBps.getOrElse(NoFee),
            createVenturePlatformRequest.hurdleBps.getOrElse(NoFee),
            createVenturePlatformRequest.notes,
            now
          )
        )
    } yield venturePlatform

  /**
    * Its deals stay, with the fees that they have.
    */
  def deletePlatform(
      owner: Subject,
      venturePlatformId: VenturePlatformId
  ): IO[PortfolioError, Unit] =
    ventureRepository
      .deletePlatform(owner, venturePlatformId)
      .flatMap(check(_, PortfolioError.VenturePlatformNotFound(venturePlatformId)))

  /**
    * All deals as they are on `asOf`, by name.
    */
  def deals(owner: Subject, asOf: LocalDate): UIO[List[VentureOverview]] =
    (ventureRepository.deals(owner) <&> ventureRepository.events(owner)).map {
      (ventureDeals, ventureEvents) =>
        val eventsOf = ventureEvents.groupBy(_.dealId)
        ventureDeals.map(ventureDeal =>
          VentureReports.overview(ventureDeal, eventsOf.getOrElse(ventureDeal.id, Nil), asOf)
        )
    }

  def deal(
      owner: Subject,
      ventureDealId: VentureDealId,
      asOf: LocalDate
  ): IO[PortfolioError, VentureDetails] =
    for {
      ventureDeal <- ventureRepository
                       .deal(owner, ventureDealId)
                       .someOrFail(PortfolioError.VentureDealNotFound(ventureDealId))
      ventureEvents <- ventureRepository.eventsOf(owner, ventureDealId)
    } yield VentureReports.details(ventureDeal, ventureEvents, asOf)

  def createDeal(
      owner: Subject,
      createVentureDealRequest: CreateVentureDealRequest
  ): IO[PortfolioError, VentureDeal] =
    for {
      _ <- check(
             isPositiveAmount(createVentureDealRequest.principal),
             PortfolioError.InvalidInput("the principal must be positive")
           )
      _ <- check(
             createVentureDealRequest.entryFee.forall(_ >= 0),
             PortfolioError.InvalidInput("the entry fee must not be negative")
           )
      _ <- checkFees(
             createVentureDealRequest.entryFeeBps,
             createVentureDealRequest.managementFeeBps,
             createVentureDealRequest.carryBps,
             createVentureDealRequest.hurdleBps
           )
      _ <- check(
             createVentureDealRequest.expectedExit.forall(
               !_.isBefore(createVentureDealRequest.investmentDate)
             ),
             PortfolioError.InvalidInput("the expected exit is before the investment")
           )
      venturePlatform <- ZIO.foreach(createVentureDealRequest.platformId)(venturePlatformId =>
                           ventureRepository
                             .platforms(owner)
                             .map(_.find(_.id == venturePlatformId))
                             .someOrFail(PortfolioError.VenturePlatformNotFound(venturePlatformId))
                         )
      feeOf = (ownFee: Option[Bps], ofPlatform: VenturePlatform => Bps) =>
                ownFee.orElse(venturePlatform.map(ofPlatform)).getOrElse(NoFee)
      entryFee = createVentureDealRequest.entryFee.getOrElse(
                   money(
                     createVentureDealRequest.principal *
                       feeOf(createVentureDealRequest.entryFeeBps, _.entryFeeBps).value / 10_000
                   )
                 )
      id          <- newId
      now         <- Clock.instant
      ventureDeal <- ventureRepository.createDeal(
                       VentureDeal(
                         VentureDealId.assume(id),
                         owner,
                         createVentureDealRequest.platformId,
                         createVentureDealRequest.name,
                         createVentureDealRequest.structure,
                         createVentureDealRequest.targetCompany,
                         createVentureDealRequest.currency,
                         createVentureDealRequest.principal,
                         entryFee,
                         createVentureDealRequest.investmentDate,
                         createVentureDealRequest.expectedExit,
                         feeOf(createVentureDealRequest.managementFeeBps, _.managementFeeBps),
                         feeOf(createVentureDealRequest.carryBps, _.carryBps),
                         feeOf(createVentureDealRequest.hurdleBps, _.hurdleBps),
                         createVentureDealRequest.notes,
                         now
                       )
                     )
    } yield ventureDeal

  /**
    * With its events.
    */
  def deleteDeal(owner: Subject, ventureDealId: VentureDealId): IO[PortfolioError, Unit] =
    ventureRepository
      .deleteDeal(owner, ventureDealId)
      .flatMap(check(_, PortfolioError.VentureDealNotFound(ventureDealId)))

  def addEvent(
      owner: Subject,
      ventureDealId: VentureDealId,
      createVentureEventRequest: CreateVentureEventRequest
  ): IO[PortfolioError, VentureEvent] = {
    val kind = createVentureEventRequest.kind
    for {
      _ <- check(
             createVentureEventRequest.amount.isDefined == kind.hasAmount &&
               createVentureEventRequest.amount.forall(isPositiveAmount),
             PortfolioError.InvalidInput(
               if (kind.hasAmount) s"${kind.key} needs a positive amount"
               else s"${kind.key} has no amount"
             )
           )
      _ <- check(
             createVentureEventRequest.valueAfter.isDefined == kind.hasValue &&
               createVentureEventRequest.valueAfter.forall(_ >= 0),
             PortfolioError.InvalidInput(
               if (kind.hasValue) s"${kind.key} needs the value afterwards, 0 or more"
               else s"${kind.key} has no value afterwards"
             )
           )
      _ <- check(
             createVentureEventRequest.manualCarry.forall(carry =>
               kind.hasCarry && carry >= 0 && createVentureEventRequest.amount.exists(carry <= _)
             ),
             PortfolioError.InvalidInput(
               "only a distribution and an exit have carry, from 0 to their amount"
             )
           )
      id           <- newId
      now          <- Clock.instant
      ventureEvent <- ventureRepository.addEvent(
                        owner,
                        VentureEvent(
                          VentureEventId.assume(id),
                          ventureDealId,
                          kind,
                          createVentureEventRequest.date,
                          createVentureEventRequest.amount,
                          createVentureEventRequest.valueAfter,
                          createVentureEventRequest.manualCarry,
                          createVentureEventRequest.notes,
                          now
                        )
                      )
    } yield ventureEvent
  }

  def deleteEvent(
      owner: Subject,
      ventureDealId: VentureDealId,
      ventureEventId: VentureEventId
  ): IO[PortfolioError, Unit] = ventureRepository.deleteEvent(owner, ventureDealId, ventureEventId)

  private def checkFees(fees: Option[Bps]*): IO[PortfolioError, Unit] =
    check(
      fees.flatten.forall(_.value <= 10_000),
      PortfolioError.InvalidInput("a fee, carry or hurdle is at most 10000 bps")
    )

}

object VentureService {

  private val NoFee = Bps(0)

  val layer: URLayer[VentureRepository, VentureService] = ZLayer.derive[VentureService]

}
