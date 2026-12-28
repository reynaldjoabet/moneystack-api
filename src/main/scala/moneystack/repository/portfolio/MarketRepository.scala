package moneystack.repository.portfolio

import java.time.{Instant, LocalDate}

import zio.*

import moneystack.model.portfolio.*
import moneystack.repository.portfolio.PortfolioColumnCodecs.given
import resourceserver.infra.CommonDatabase
import resourceserver.model.jose.Subject
import com.augustnagro.magnum.*

/**
  * The instrument catalogue with classifications and quotes, and the FX rates. An asset is shared
  * by all users, or belongs to one user, and then nobody else can see or use it.
  */
final class MarketRepository(database: CommonDatabase) {

  import MarketRepository.{AssetCols, AssetTables}

  /**
    * See [[MarketRepository.addOwn]].
    */
  def createOwn(owner: Subject, a: Asset): IO[PortfolioError, Unit] =
    database.runOrRollback(MarketRepository.addOwn(owner, List(a)))

  /**
    * Adds an asset for all users. False if they share one with this symbol already.
    */
  def createShared(a: Asset): UIO[Boolean] =
    database.run(
      sql"""INSERT INTO portfolio.assets (id, symbol, name, kind, currency, created_at)
            VALUES (${a.id}, ${a.symbol}, ${a.name}, ${a.kind}, ${a.currency}, ${a.createdAt})
            ON CONFLICT (symbol) DO NOTHING""".update.run() == 1
    )

  /**
    * What `owner` can use: the shared assets and their own, by symbol. Both may have the same
    * symbol, when the shared one came later; then their own is the last.
    */
  def assets(owner: Subject): UIO[List[Asset]] =
    database.run(
      sql"""SELECT $AssetCols FROM $AssetTables WHERE o.asset_id IS NULL OR o.owner_id = $owner
            ORDER BY coalesce(o.symbol, a.symbol), o.asset_id NULLS FIRST"""
        .query[Asset]
        .run()
        .toList
    )

  /**
    * The one that `owner` means with this symbol: their own before the shared one.
    */
  def assetBySymbol(owner: Subject, s: Symbol): UIO[Option[Asset]] =
    database.run(
      // The last condition matters: the symbol of somebody else's asset in portfolio.assets is its id
      sql"""SELECT $AssetCols FROM $AssetTables
            WHERE a.id IN (SELECT asset_id FROM portfolio.own_assets WHERE owner_id = $owner AND symbol = $s
                           UNION ALL SELECT id FROM portfolio.assets WHERE symbol = $s)
              AND (o.asset_id IS NULL OR o.owner_id = $owner)
            ORDER BY o.asset_id NULLS LAST LIMIT 1""".query[Asset].run().headOption
    )

  /**
    * Those of `ids` that all users share.
    */
  def sharedAmong(ids: List[AssetId]): UIO[Set[AssetId]] =
    database.run(
      sql"""SELECT a.id FROM $AssetTables WHERE a.id = ANY($ids) AND o.asset_id IS NULL"""
        .query[AssetId]
        .run()
        .toSet
    )

  def isOwn(owner: Subject, id: AssetId): UIO[Boolean] =
    database.run(
      sql"SELECT asset_id FROM portfolio.own_assets WHERE asset_id = $id AND owner_id = $owner"
        .query[AssetId]
        .run()
        .nonEmpty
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

  def classifications(assets: List[AssetId]): UIO[List[Classification]] =
    if (assets.isEmpty) ZIO.succeed(Nil)
    else
      database.run(
        sql"""SELECT asset_id, taxonomy, category, weight_bps FROM portfolio.classifications
              WHERE asset_id = ANY($assets) ORDER BY asset_id, taxonomy, category"""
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
      sql"""SELECT $AssetCols, w.added_at FROM $AssetTables
            JOIN portfolio.watchlist w ON w.asset_id = a.id
            WHERE w.owner_id = $owner AND (o.asset_id IS NULL OR o.owner_id = $owner)
            ORDER BY coalesce(o.symbol, a.symbol)"""
        .query[(Asset, Instant)]
        .run()
        .toList
    )

  /**
    * False if there is no such asset for `owner`; watching one twice changes nothing.
    */
  def watch(owner: Subject, asset: AssetId, at: Instant): UIO[Boolean] =
    database.runInTransaction {
      val exists =
        sql"""SELECT a.id FROM $AssetTables
              WHERE a.id = $asset AND (o.asset_id IS NULL OR o.owner_id = $owner) FOR KEY SHARE OF a"""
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
    * Most assets of their own that one user has.
    */
  val MaxAssetsPerUser = 500

  // An asset of one user has its symbol in own_assets, see V7__own_assets.sql
  private val AssetTables = SqlLiteral(
    "portfolio.assets a LEFT JOIN portfolio.own_assets o ON o.asset_id = a.id"
  )

  // In the order of the fields of Asset
  private val AssetCols = SqlLiteral(
    "a.id, coalesce(o.symbol, a.symbol), a.name, a.kind, a.currency, a.created_at, o.asset_id IS NULL"
  )

  /**
    * Adds all of them for `owner` alone, or refuses them; the transaction must then be rolled back.
    * Refused when the user has the symbol already, when all users share an asset with it, or when
    * they are more than one user may have: every report reads all of the user's.
    */
  def addOwn(owner: Subject, as: List[Asset])(using DbTx): Either[PortfolioError, Unit] =
    if (as.isEmpty) Right(())
    else {
      // One at a time for each user, or several requests at once would each find room for themselves
      val _ =
        sql"SELECT 1 FROM (SELECT pg_advisory_xact_lock(hashtextextended('own_assets:' || $owner, 0))) AS l"
          .query[Int]
          .run()
      val before =
        sql"SELECT count(*)::int4 FROM portfolio.own_assets WHERE owner_id = $owner"
          .query[Int]
          .run()
          .sum
      val symbols = as.map(a => a.symbol: String)
      val taken   =
        sql"""SELECT symbol FROM portfolio.assets WHERE symbol = ANY($symbols)
              UNION ALL SELECT symbol FROM portfolio.own_assets WHERE owner_id = $owner AND symbol = ANY($symbols)"""
          .query[Symbol]
          .run()
          .headOption
      if (before + as.size > MaxAssetsPerUser) Left(PortfolioError.TooManyAssets)
      else
        taken match {
          case Some(symbol) => Left(PortfolioError.DuplicateSymbol(symbol))
          case None         =>
            val _ = batchUpdate(as)(a =>
              sql"""INSERT INTO portfolio.assets (id, symbol, name, kind, currency, created_at)
                    VALUES (${a.id}, replace(${a.id}::text, '-', ''), ${a.name}, ${a.kind}, ${a.currency}, ${a.createdAt})""".update
            )
            val _ = batchUpdate(as)(a =>
              sql"INSERT INTO portfolio.own_assets (asset_id, owner_id, symbol) VALUES (${a.id}, $owner, ${a.symbol})".update
            )
            Right(())
        }
    }

  val layer: URLayer[CommonDatabase, MarketRepository] = ZLayer.derive[MarketRepository]

}
