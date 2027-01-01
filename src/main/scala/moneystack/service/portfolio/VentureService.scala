package moneystack.service.portfolio

import java.time.LocalDate

import zio.*

import moneystack.http.request.portfolio.{NewVentureDeal, NewVentureEvent, NewVenturePlatform}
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
      newVenturePlatform: NewVenturePlatform
  ): IO[PortfolioError, VenturePlatform] =
    for {
      _ <- checkFees(
             newVenturePlatform.entryFeeBps,
             newVenturePlatform.managementFeeBps,
             newVenturePlatform.carryBps,
             newVenturePlatform.hurdleBps
           )
      id              <- newId
      now             <- Clock.instant
      venturePlatform <-
        ventureRepository.createPlatform(
          VenturePlatform(
            VenturePlatformId.assume(id),
            owner,
            newVenturePlatform.name,
            newVenturePlatform.entryFeeBps.getOrElse(NoFee),
            newVenturePlatform.managementFeeBps.getOrElse(NoFee),
            newVenturePlatform.carryBps.getOrElse(NoFee),
            newVenturePlatform.hurdleBps.getOrElse(NoFee),
            newVenturePlatform.notes,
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

  def createDeal(owner: Subject, newVentureDeal: NewVentureDeal): IO[PortfolioError, VentureDeal] =
    for {
      _ <- check(
             isPositiveAmount(newVentureDeal.principal),
             PortfolioError.InvalidInput("the principal must be positive")
           )
      _ <- check(
             newVentureDeal.entryFee.forall(_ >= 0),
             PortfolioError.InvalidInput("the entry fee must not be negative")
           )
      _ <- checkFees(
             newVentureDeal.entryFeeBps,
             newVentureDeal.managementFeeBps,
             newVentureDeal.carryBps,
             newVentureDeal.hurdleBps
           )
      _ <- check(
             newVentureDeal.expectedExit.forall(!_.isBefore(newVentureDeal.investmentDate)),
             PortfolioError.InvalidInput("the expected exit is before the investment")
           )
      venturePlatform <- ZIO.foreach(newVentureDeal.platformId)(venturePlatformId =>
                           ventureRepository
                             .platforms(owner)
                             .map(_.find(_.id == venturePlatformId))
                             .someOrFail(PortfolioError.VenturePlatformNotFound(venturePlatformId))
                         )
      feeOf = (ownFee: Option[Bps], ofPlatform: VenturePlatform => Bps) =>
                ownFee.orElse(venturePlatform.map(ofPlatform)).getOrElse(NoFee)
      entryFee = newVentureDeal.entryFee.getOrElse(
                   money(
                     newVentureDeal.principal *
                       feeOf(newVentureDeal.entryFeeBps, _.entryFeeBps).value / 10_000
                   )
                 )
      id          <- newId
      now         <- Clock.instant
      ventureDeal <- ventureRepository.createDeal(
                       VentureDeal(
                         VentureDealId.assume(id),
                         owner,
                         newVentureDeal.platformId,
                         newVentureDeal.name,
                         newVentureDeal.structure,
                         newVentureDeal.targetCompany,
                         newVentureDeal.currency,
                         newVentureDeal.principal,
                         entryFee,
                         newVentureDeal.investmentDate,
                         newVentureDeal.expectedExit,
                         feeOf(newVentureDeal.managementFeeBps, _.managementFeeBps),
                         feeOf(newVentureDeal.carryBps, _.carryBps),
                         feeOf(newVentureDeal.hurdleBps, _.hurdleBps),
                         newVentureDeal.notes,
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
      newVentureEvent: NewVentureEvent
  ): IO[PortfolioError, VentureEvent] = {
    val kind = newVentureEvent.kind
    for {
      _ <- check(
             newVentureEvent.amount.isDefined == kind.hasAmount &&
               newVentureEvent.amount.forall(isPositiveAmount),
             PortfolioError.InvalidInput(
               if (kind.hasAmount) s"${kind.key} needs a positive amount"
               else s"${kind.key} has no amount"
             )
           )
      _ <- check(
             newVentureEvent.valueAfter.isDefined == kind.hasValue &&
               newVentureEvent.valueAfter.forall(_ >= 0),
             PortfolioError.InvalidInput(
               if (kind.hasValue) s"${kind.key} needs the value afterwards, 0 or more"
               else s"${kind.key} has no value afterwards"
             )
           )
      _ <- check(
             newVentureEvent.manualCarry.forall(carry =>
               kind.hasCarry && carry >= 0 && newVentureEvent.amount.exists(carry <= _)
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
                          newVentureEvent.date,
                          newVentureEvent.amount,
                          newVentureEvent.valueAfter,
                          newVentureEvent.manualCarry,
                          newVentureEvent.notes,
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
