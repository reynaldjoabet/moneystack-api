package moneystack.repository.portfolio

import java.time.Instant

import zio.*

import moneystack.model.portfolio.*
import moneystack.repository.codecs.given
import moneystack.repository.codecs.portfolio.given
import resourceserver.infra.PostgresDatabase
import resourceserver.model.jose.Subject
import com.augustnagro.magnum.*

/**
  * The prices that users wait for. Scoped to an owner.
  */
final class PriceAlertRepository(database: PostgresDatabase) {

  import PriceAlertRepository.*

  def list(owner: Subject): UIO[List[PriceAlert]] =
    database.connectOrDie(
      sql"""SELECT $Columns FROM portfolio.price_alerts WHERE owner_id = $owner
            ORDER BY created_at DESC, id""".query[PriceAlert].run().toList
    )

  /**
    * The alert as it was saved. None when the owner has as many as one may.
    */
  def create(owner: Subject, priceAlert: PriceAlert): UIO[Option[PriceAlert]] =
    database.transactOrDie {
      // One at a time for each user, or several requests at once would each find room for themselves
      val _ =
        sql"SELECT 1 FROM (SELECT pg_advisory_xact_lock(hashtextextended('price_alerts:' || $owner, 0))) AS l"
          .query[Int]
          .run()
      sql"""INSERT INTO portfolio.price_alerts (owner_id, $Columns)
            SELECT $owner, $priceAlert
            WHERE (SELECT count(*) FROM portfolio.price_alerts WHERE owner_id = $owner) < $MaxPerUser
            RETURNING $Columns""".returning[PriceAlert].run().headOption
    }

  def delete(owner: Subject, priceAlertId: PriceAlertId): UIO[Boolean] =
    database.connectOrDie(
      sql"DELETE FROM portfolio.price_alerts WHERE id = $priceAlertId AND owner_id = $owner".update
        .run() == 1
    )

}

object PriceAlertRepository {

  private val MaxPerUser = 100

  private val Columns = SqlLiteral("id, asset_id, direction, price, created_at, triggered_at")

  /**
    * Ends the alerts whose price the newest quote has reached. Quotes from before the alert don't
    * count. For the worker.
    */
  def trigger(limit: Int, now: Instant)(using DbTx): List[ReachedPrice] =
    sql"""WITH reached AS (
            SELECT p.id, q.quote_date, q.close FROM portfolio.price_alerts p
            CROSS JOIN LATERAL (
              SELECT quote_date, close FROM portfolio.quotes
              WHERE asset_id = p.asset_id AND quote_date <= $now::date ORDER BY quote_date DESC LIMIT 1
            ) q
            WHERE p.triggered_at IS NULL AND q.quote_date >= p.created_at::date
              AND CASE p.direction WHEN 'above' THEN q.close >= p.price ELSE q.close <= p.price END
            ORDER BY p.id LIMIT $limit FOR UPDATE OF p SKIP LOCKED
          ), ended AS (
            UPDATE portfolio.price_alerts p SET triggered_at = $now FROM reached WHERE p.id = reached.id
            RETURNING p.id, p.owner_id, p.asset_id, p.direction, p.price, reached.quote_date, reached.close
          )
          SELECT e.id, e.owner_id, coalesce(o.symbol, a.symbol), a.currency, e.direction, e.price, e.quote_date, e.close
          FROM ended e JOIN portfolio.assets a ON a.id = e.asset_id
          LEFT JOIN portfolio.own_assets o ON o.asset_id = a.id
          ORDER BY e.id""".query[ReachedPrice].run().toList

  val layer: URLayer[PostgresDatabase, PriceAlertRepository] = ZLayer.derive[PriceAlertRepository]

}
