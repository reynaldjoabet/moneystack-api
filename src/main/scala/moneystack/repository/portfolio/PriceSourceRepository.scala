package moneystack.repository.portfolio

import java.time.{Instant, LocalDate}

import zio.*

import moneystack.model.portfolio.*
import moneystack.repository.codecs.given
import moneystack.repository.codecs.portfolio.given
import moneystack.repository.UserDatabase
import resourceserver.model.jose.Subject
import com.augustnagro.magnum.*

/**
  * Where the prices of assets come from, and the prices that were loaded from there.
  */
final class PriceSourceRepository(database: UserDatabase) {

  import PriceSourceRepository.*

  /**
    * None when the asset has no source.
    */
  def find(assetId: AssetId): UIO[Option[PriceSource]] =
    database.connectWithoutUser(
      sql"SELECT $Columns FROM portfolio.price_sources WHERE asset_id = $assetId"
        .query[PriceSource]
        .run()
        .headOption
    )

  /**
    * Sets the source of an asset, or replaces it. What was loaded before stays.
    */
  def save(priceSource: PriceSource): UIO[Unit] =
    database.connectWithoutUser(PriceSourceRepository.store(priceSource))

  /**
    * As [[save]], for an asset of `owner`. False when that would be more than `limit` of theirs.
    */
  def saveOwn(owner: Subject, priceSource: PriceSource, limit: Int): UIO[Boolean] =
    database.transactAs(owner) {
      // One at a time for each user, or several requests at once would each find room for themselves
      val _ =
        sql"SELECT 1 FROM (SELECT pg_advisory_xact_lock(hashtextextended('price_sources:' || $owner, 0))) AS l"
          .query[Int]
          .run()
      val others =
        sql"""SELECT count(*)::int4 FROM portfolio.price_sources s
              JOIN portfolio.own_assets o ON o.asset_id = s.asset_id
              WHERE o.owner_id = $owner AND s.asset_id <> ${priceSource.assetId}"""
          .query[Int]
          .run()
          .sum
      if (others < limit) PriceSourceRepository.store(priceSource)
      others < limit
    }

  /**
    * False when it had none.
    */
  def delete(owner: Option[Subject], assetId: AssetId): UIO[Boolean] =
    database.transactForAsset(owner)(
      sql"DELETE FROM portfolio.price_sources WHERE asset_id = $assetId".update.run() > 0
    )

  // ---- for the job, whose database user can do nothing else ----

  /**
    * What has to be loaded, first what was checked longest ago.
    *
    * @param overlapDays
    *   how many days are loaded again, because the newest price was from the middle of a day
    */
  def requests(overlapDays: Int, limit: Int): UIO[List[PriceRequest]] =
    database.connectWithoutUser(
      sql"""SELECT s.provider, s.provider_symbol, a.currency, min(${neededFrom(overlapDays)})
            FROM portfolio.price_sources s JOIN portfolio.assets a ON a.id = s.asset_id
            GROUP BY s.provider, s.provider_symbol, a.currency
            ORDER BY min(coalesce(s.checked_at, '-infinity')), s.provider, s.provider_symbol, a.currency
            LIMIT $limit""".query[PriceRequest].run().toList
    )

  /**
    * Adds the prices to every asset that wants them, and corrects those that are different.
    *
    * @param overlapDays
    *   the same as in [[requests]]. An asset that got its source since then and needs earlier days
    *   is left for the next run
    * @return
    *   how many prices were added or corrected
    */
  def store(
      priceRequest: PriceRequest,
      closePrices: List[ClosePrice],
      overlapDays: Int,
      at: Instant
  ): UIO[Int] = {
    val dates  = closePrices.map(_.date)
    val closes = closePrices.map(_.close.bigDecimal.toPlainString)
    val newest = closePrices.map(_.date).maxOption
    val wanted =
      sql"${wanting(priceRequest)} AND ${neededFrom(overlapDays)} >= ${priceRequest.from}"
    database.transactWithoutUser {
      val changed =
        sql"""INSERT INTO portfolio.quotes AS stored (asset_id, quote_date, close)
              SELECT s.asset_id, loaded.quote_date, loaded.close
              FROM portfolio.price_sources s JOIN portfolio.assets a ON a.id = s.asset_id
              CROSS JOIN unnest($dates, $closes::numeric[]) AS loaded(quote_date, close)
              WHERE $wanted AND loaded.quote_date >= s.since
              ORDER BY s.asset_id, loaded.quote_date
              ON CONFLICT (asset_id, quote_date) DO UPDATE SET close = EXCLUDED.close
              WHERE stored.close <> EXCLUDED.close""".update.run()
      val _ =
        sql"""UPDATE portfolio.price_sources s
              SET checked_at = $at, problem = NULL, loaded_until = coalesce(greatest(s.loaded_until, $newest), s.loaded_until)
              FROM portfolio.assets a WHERE a.id = s.asset_id AND $wanted""".update.run()
      changed
    }
  }

  def recordProblem(
      priceRequest: PriceRequest,
      priceProblem: PriceProblem,
      at: Instant
  ): UIO[Unit] =
    database
      .connectWithoutUser(
        sql"""UPDATE portfolio.price_sources s SET checked_at = $at, problem = $priceProblem
              FROM portfolio.assets a WHERE a.id = s.asset_id AND ${wanting(priceRequest)}""".update
          .run()
      )
      .unit

}

object PriceSourceRepository {

  private val Columns = SqlLiteral(
    "asset_id, provider, provider_symbol, since, checked_at, loaded_until, problem"
  )

  // The first day that an asset still needs
  private def neededFrom(overlapDays: Int): Frag =
    sql"greatest(s.since, s.loaded_until - $overlapDays)"

  private def wanting(priceRequest: PriceRequest): Frag =
    sql"""s.provider = ${priceRequest.provider} AND s.provider_symbol = ${priceRequest.providerSymbol}
          AND a.currency = ${priceRequest.currency}"""

  private def store(priceSource: PriceSource)(using DbCon): Unit = {
    val _ =
      sql"""INSERT INTO portfolio.price_sources ($Columns) VALUES ($priceSource)
            ON CONFLICT (asset_id) DO UPDATE
            SET provider = EXCLUDED.provider, provider_symbol = EXCLUDED.provider_symbol, since = EXCLUDED.since,
                checked_at = NULL, loaded_until = NULL, problem = NULL""".update.run()
  }

  val layer: URLayer[UserDatabase, PriceSourceRepository] = ZLayer.derive[PriceSourceRepository]

}
