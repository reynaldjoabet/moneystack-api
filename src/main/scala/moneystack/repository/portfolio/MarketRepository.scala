package moneystack.repository.portfolio

import java.time.{Instant, LocalDate}

import zio.*

import moneystack.model.portfolio.*
import moneystack.repository.portfolio.PortfolioColumnCodecs.given
import resourceserver.infra.CommonDatabase
import resourceserver.model.jose.Subject
import com.augustnagro.magnum.*

/**
  * The shared instrument catalogue with classifications, quotes and FX rates.
  */
final class MarketRepository(database: CommonDatabase) {

  import MarketRepository.AssetCols

  /**
    * See [[MarketRepository.addAssets]].
    */
  def createAsset(author: Subject, a: Asset): IO[PortfolioError, Unit] =
    database.runOrRollback(MarketRepository.addAssets(author, List(a)))

  def assets: UIO[List[Asset]] =
    database.run(
      sql"SELECT $AssetCols FROM portfolio.assets ORDER BY symbol".query[Asset].run().toList
    )

  def assetBySymbol(s: Symbol): UIO[Option[Asset]] =
    database.run(
      sql"SELECT $AssetCols FROM portfolio.assets WHERE symbol = $s".query[Asset].run().headOption
    )

  /**
    * Replaces an asset's categories under one taxonomy.
    */
  def classify(asset: AssetId, taxonomy: Taxonomy, cs: List[Classification]): UIO[Unit] =
    database.runInTransaction {
      val _ =
        sql"DELETE FROM portfolio.classifications WHERE asset_id = $asset AND taxonomy = $taxonomy".update
          .run()
      val _ = batchUpdate(cs)(c =>
        sql"INSERT INTO portfolio.classifications (asset_id, taxonomy, category, weight_bps) VALUES ($c)".update
      )
    }

  def classifications: UIO[List[Classification]] =
    database.run(
      sql"SELECT asset_id, taxonomy, category, weight_bps FROM portfolio.classifications ORDER BY asset_id, taxonomy, category"
        .query[Classification]
        .run()
        .toList
    )

  // In the same order every time, so that two uploads can't deadlock
  def upsertQuotes(qs: List[Quote]): UIO[Unit] =
    database.runInTransaction {
      val _ = batchUpdate(qs.sortBy(q => s"${q.assetId}${q.date}"))(q =>
        sql"""INSERT INTO portfolio.quotes (asset_id, quote_date, close) VALUES ($q)
              ON CONFLICT (asset_id, quote_date) DO UPDATE SET close = EXCLUDED.close""".update
      )
    }

  def quotes(assets: List[AssetId]): UIO[List[Quote]] =
    if (assets.isEmpty) ZIO.succeed(Nil)
    else
      database.run(
        sql"SELECT asset_id, quote_date, close FROM portfolio.quotes WHERE asset_id = ANY($assets) ORDER BY asset_id, quote_date"
          .query[Quote]
          .run()
          .toList
      )

  /**
    * Each asset's latest quote on or before `date`.
    */
  def latestQuotes(assets: List[AssetId], date: LocalDate): UIO[List[Quote]] =
    if (assets.isEmpty) ZIO.succeed(Nil)
    else
      database.run(
        sql"""SELECT q.asset_id, q.quote_date, q.close FROM portfolio.assets a
              CROSS JOIN LATERAL (
                SELECT asset_id, quote_date, close FROM portfolio.quotes
                WHERE asset_id = a.id AND quote_date <= $date ORDER BY quote_date DESC LIMIT 1
              ) q
              WHERE a.id = ANY($assets)""".query[Quote].run().toList
      )

  /**
    * Each asset's latest `n` quotes on or before `date`.
    */
  def recentQuotes(assets: List[AssetId], date: LocalDate, n: Int): UIO[List[Quote]] =
    if (assets.isEmpty) ZIO.succeed(Nil)
    else
      database.run(
        sql"""SELECT q.asset_id, q.quote_date, q.close FROM portfolio.assets a
              CROSS JOIN LATERAL (
                SELECT asset_id, quote_date, close FROM portfolio.quotes
                WHERE asset_id = a.id AND quote_date <= $date ORDER BY quote_date DESC LIMIT $n
              ) q
              WHERE a.id = ANY($assets)""".query[Quote].run().toList
      )

  /**
    * The assets `owner` follows, by symbol, and since when.
    */
  def watchlist(owner: Subject): UIO[List[(Asset, Instant)]] =
    database.run(
      sql"""SELECT a.id, a.symbol, a.name, a.kind, a.currency, a.created_at, w.added_at FROM portfolio.watchlist w
            JOIN portfolio.assets a ON a.id = w.asset_id WHERE w.owner_id = $owner ORDER BY a.symbol"""
        .query[(Asset, Instant)]
        .run()
        .toList
    )

  /**
    * False if there is no such asset; watching one twice changes nothing.
    */
  def watch(owner: Subject, asset: AssetId, at: Instant): UIO[Boolean] =
    database.runInTransaction {
      val exists = sql"SELECT id FROM portfolio.assets WHERE id = $asset FOR KEY SHARE"
        .query[AssetId]
        .run()
        .nonEmpty
      if (exists) {
        val _ =
          sql"""INSERT INTO portfolio.watchlist (owner_id, asset_id, added_at) VALUES ($owner, $asset, $at)
                      ON CONFLICT DO NOTHING""".update.run()
      }
      exists
    }

  def unwatch(owner: Subject, asset: AssetId): UIO[Boolean] =
    database.run(
      sql"DELETE FROM portfolio.watchlist WHERE owner_id = $owner AND asset_id = $asset".update
        .run() > 0
    )

  def upsertFx(rs: List[FxRate]): UIO[Unit] =
    database.runInTransaction {
      val _ = batchUpdate(rs.sortBy(r => s"${r.from}${r.to}${r.date}"))(r =>
        sql"""INSERT INTO portfolio.fx_rates (from_ccy, to_ccy, rate_date, rate) VALUES ($r)
              ON CONFLICT (from_ccy, to_ccy, rate_date) DO UPDATE SET rate = EXCLUDED.rate""".update
      )
    }

  def fxRates: UIO[List[FxRate]] =
    database.run(
      sql"SELECT from_ccy, to_ccy, rate_date, rate FROM portfolio.fx_rates ORDER BY rate_date"
        .query[FxRate]
        .run()
        .toList
    )

}

object MarketRepository {

  /**
    * Most assets that one user adds to the catalogue.
    */
  val MaxAssetsPerUser = 500

  private val AssetCols = SqlLiteral("id, symbol, name, kind, currency, created_at")

  /**
    * Adds all of them for `author`, or refuses them; the transaction must then be rolled back.
    * Refused when a symbol is taken, also by a request at the same moment (the unique key decides),
    * or when they are more than one user may add: every report of every user reads the whole
    * catalogue.
    */
  def addAssets(author: Subject, as: List[Asset])(using DbTx): Either[PortfolioError, Unit] =
    if (as.isEmpty) Right(())
    else {
      // One at a time for each user, or several requests at once would each find room for themselves
      val _ =
        sql"SELECT 1 FROM (SELECT pg_advisory_xact_lock(hashtextextended('asset_authors:' || $author, 0))) AS l"
          .query[Int]
          .run()
      val before =
        sql"SELECT count(*)::int4 FROM portfolio.asset_authors WHERE owner_id = $author"
          .query[Int]
          .run()
          .sum
      if (before + as.size > MaxAssetsPerUser) Left(PortfolioError.TooManyAssets)
      else {
        // In the same order every time, so that two imports can't deadlock
        val sorted = as.sortBy(a => a.symbol: String)
        val _      = batchUpdate(sorted)(a =>
          sql"INSERT INTO portfolio.assets ($AssetCols) VALUES ($a) ON CONFLICT (symbol) DO NOTHING".update
        )
        val added =
          sql"SELECT id FROM portfolio.assets WHERE id = ANY(${as.map(_.id)})"
            .query[AssetId]
            .run()
            .toSet
        sorted.find(a => !added(a.id)) match {
          case Some(taken) => Left(PortfolioError.DuplicateSymbol(taken.symbol))
          case None        =>
            val _ = batchUpdate(sorted)(a =>
              sql"INSERT INTO portfolio.asset_authors (asset_id, owner_id, added_at) VALUES (${a.id}, $author, ${a.createdAt})".update
            )
            Right(())
        }
      }
    }

  val layer: URLayer[CommonDatabase, MarketRepository] = ZLayer.derive[MarketRepository]

}
