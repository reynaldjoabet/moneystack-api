package moneystack.repository.portfolio

import zio.*

import moneystack.model.error.PortfolioError
import moneystack.model.portfolio.*
import moneystack.repository.codecs.given
import moneystack.repository.codecs.portfolio.given
import moneystack.repository.UserDatabase
import resourceserver.infra.PostgresDatabase
import resourceserver.model.jose.Subject
import com.augustnagro.magnum.*

/**
  * Private investments, whom they were made through, and what happened to them. Scoped to an owner.
  */
final class VentureRepository(database: UserDatabase) {

  private val PlatformColumns = SqlLiteral(
    "id, owner_id, name, entry_fee_bps, management_fee_bps, carry_bps, hurdle_bps, notes, created_at"
  )

  private val DealColumns = SqlLiteral(
    """id, owner_id, platform_id, name, structure, target_company, currency, principal, entry_fee, investment_date,
       expected_exit, management_fee_bps, carry_bps, hurdle_bps, notes, created_at"""
  )

  private val EventColumns = SqlLiteral(
    "id, deal_id, kind, event_date, amount, value_after, manual_carry, notes, created_at"
  )

  def createPlatform(venturePlatform: VenturePlatform): UIO[VenturePlatform] =
    database.transactAs(venturePlatform.ownerId)(
      sql"INSERT INTO portfolio.venture_platforms ($PlatformColumns) VALUES ($venturePlatform) RETURNING $PlatformColumns"
        .returning[VenturePlatform]
        .run()
        .head
    )

  def platforms(owner: Subject): UIO[List[VenturePlatform]] =
    database.readAs(owner)(
      sql"SELECT $PlatformColumns FROM portfolio.venture_platforms WHERE owner_id = $owner ORDER BY name, id"
        .query[VenturePlatform]
        .run()
        .toList
    )

  /**
    * Its deals stay, without a platform. False if `owner` has no such platform.
    */
  def deletePlatform(owner: Subject, venturePlatformId: VenturePlatformId): UIO[Boolean] =
    database.transactAs(owner)(
      sql"DELETE FROM portfolio.venture_platforms WHERE id = $venturePlatformId AND owner_id = $owner".update
        .run() > 0
    )

  def createDeal(ventureDeal: VentureDeal): UIO[VentureDeal] =
    database.transactAs(ventureDeal.ownerId)(
      sql"INSERT INTO portfolio.venture_deals ($DealColumns) VALUES ($ventureDeal) RETURNING $DealColumns"
        .returning[VentureDeal]
        .run()
        .head
    )

  def deals(owner: Subject): UIO[List[VentureDeal]] =
    database.readAs(owner)(
      sql"SELECT $DealColumns FROM portfolio.venture_deals WHERE owner_id = $owner ORDER BY name, id"
        .query[VentureDeal]
        .run()
        .toList
    )

  def deal(owner: Subject, ventureDealId: VentureDealId): UIO[Option[VentureDeal]] =
    database.readAs(owner)(
      sql"SELECT $DealColumns FROM portfolio.venture_deals WHERE id = $ventureDealId AND owner_id = $owner"
        .query[VentureDeal]
        .run()
        .headOption
    )

  /**
    * With its events. False if `owner` has no such deal.
    */
  def deleteDeal(owner: Subject, ventureDealId: VentureDealId): UIO[Boolean] =
    database.transactAs(owner)(
      sql"DELETE FROM portfolio.venture_deals WHERE id = $ventureDealId AND owner_id = $owner".update
        .run() > 0
    )

  /**
    * The events of all of `owner`'s deals.
    */
  def events(owner: Subject): UIO[List[VentureEvent]] =
    database.readAs(owner)(
      sql"""SELECT e.id, e.deal_id, e.kind, e.event_date, e.amount, e.value_after, e.manual_carry, e.notes, e.created_at
            FROM portfolio.venture_events e JOIN portfolio.venture_deals d ON d.id = e.deal_id
            WHERE d.owner_id = $owner ORDER BY e.event_date, e.created_at, e.id"""
        .query[VentureEvent]
        .run()
        .toList
    )

  /**
    * The events of a deal, whose owner the caller has checked.
    */
  def eventsOf(user: Subject, ventureDealId: VentureDealId): UIO[List[VentureEvent]] =
    database.readAs(user)(readEvents(ventureDealId))

  private def readEvents(ventureDealId: VentureDealId)(using DbCon): List[VentureEvent] =
    sql"SELECT $EventColumns FROM portfolio.venture_events WHERE deal_id = $ventureDealId ORDER BY event_date, created_at, id"
      .query[VentureEvent]
      .run()
      .toList

  /**
    * Records an event if the deal's events are possible together with it.
    */
  def addEvent(owner: Subject, ventureEvent: VentureEvent): IO[PortfolioError, VentureEvent] =
    changeEvents(owner, ventureEvent.dealId)(ventureEvents => Right(ventureEvent :: ventureEvents))(
      sql"INSERT INTO portfolio.venture_events ($EventColumns) VALUES ($ventureEvent) RETURNING $EventColumns"
        .returning[VentureEvent]
        .run()
        .head
    )

  /**
    * Deletes an event if the others are possible without it.
    */
  def deleteEvent(
      owner: Subject,
      ventureDealId: VentureDealId,
      ventureEventId: VentureEventId
  ): IO[PortfolioError, Unit] =
    changeEvents(owner, ventureDealId)(ventureEvents =>
      if (ventureEvents.exists(_.id == ventureEventId))
        Right(ventureEvents.filterNot(_.id == ventureEventId))
      else Left(PortfolioError.VentureEventNotFound(ventureEventId))
    )(
      PostgresDatabase.expectOneRow(
        sql"DELETE FROM portfolio.venture_events WHERE id = $ventureEventId AND deal_id = $ventureDealId".update
          .run()
      )
    )

  /**
    * Of two changes of a deal at the same moment, the second one waits and then sees the first.
    *
    * @param events
    *   what the events will be
    */
  private def changeEvents[A](owner: Subject, ventureDealId: VentureDealId)(
      events: List[VentureEvent] => Either[PortfolioError, List[VentureEvent]]
  )(write: DbTx ?=> A): IO[PortfolioError, A] =
    database.transactOrRollbackAs(owner) {
      for {
        ventureDeal <-
          sql"SELECT $DealColumns FROM portfolio.venture_deals WHERE id = $ventureDealId AND owner_id = $owner FOR NO KEY UPDATE"
            .query[VentureDeal]
            .run()
            .headOption
            .toRight(PortfolioError.VentureDealNotFound(ventureDealId))
        ventureEvents <- events(readEvents(ventureDealId))
        _             <- VenturePosition
               .problem(ventureDeal, ventureEvents)
               .map(PortfolioError.ImpossibleVentureEvents(_))
               .toLeft(())
      } yield write
    }

}

object VentureRepository {
  val layer: URLayer[UserDatabase, VentureRepository] = ZLayer.derive[VentureRepository]
}
