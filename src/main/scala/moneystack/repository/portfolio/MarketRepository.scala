package moneystack.repository.portfolio

import java.time.{Instant, LocalDate}

import zio.*

import moneystack.model.error.PortfolioError
import moneystack.model.money.{CurrencyCode, FxQuote, FxTable}
import moneystack.model.portfolio.*
import moneystack.model.Period
import moneystack.repository.codecs.given
import moneystack.repository.codecs.portfolio.given
import moneystack.repository.money.FxRateQuery
import moneystack.repository.UserDatabase
import resourceserver.model.jose.Subject
import com.augustnagro.magnum.*

/**
  * The instrument catalogue with classifications and quotes, and the FX rates. An asset is shared
  * by all users, or belongs to one user, and then nobody else can see or use it.
  */
final class MarketRepository(database: UserDatabase) {

  import MarketRepository.{AssetColumns, AssetTables, IsShared}

  /**
    * See [[MarketRepository.addOwn]]. Answers the asset as it was saved.
    */
  def createOwn(owner: Subject, asset: Asset): IO[PortfolioError, Asset] =
    database.transactOrRollbackAs(owner)(
      MarketRepository
        .addOwn(owner, List(asset))
        // Two tables hold it, so it is read back instead of taken from RETURNING
        .map(_ => MarketRepository.usableAssets(owner, List(asset.id)).head)
    )

  /**
    * Adds an asset for all users, and answers it as it was saved. None if they share one with this
    * symbol already.
    */
  def createShared(asset: Asset): UIO[Option[Asset]] =
    database.transactWithoutUser(
      sql"""INSERT INTO portfolio.assets (id, symbol, name, kind, currency, created_at)
            VALUES (${asset.id}, ${asset.symbol}, ${asset.name}, ${asset.kind}, ${asset.currency}, ${asset.createdAt})
            ON CONFLICT (symbol) DO NOTHING
            RETURNING id, symbol, name, kind, currency, created_at, true"""
        .returning[Asset]
        .run()
        .headOption
    )

  /**
    * What `owner` can use, the shared assets and their own: the first `limit` with a symbol after
    * `afterSymbol`. One more when the last symbol is that of a shared asset and of their own.
    */
  def assets(owner: Subject, afterSymbol: Option[Symbol], limit: Int): UIO[List[Asset]] = {
    def later(symbol: SqlLiteral): Frag = afterSymbol.fold(sql"")(s => sql"AND $symbol > $s")
    database.transactWithoutUser(
      // Each half is in the order of its index, so it reads no more than `limit` rows
      sql"""SELECT id, symbol, name, kind, currency, created_at, shared FROM (
              (SELECT id, symbol, name, kind, currency, created_at, true AS shared FROM portfolio.assets
               WHERE $IsShared ${later(SqlLiteral("symbol"))} ORDER BY symbol LIMIT $limit)
              UNION ALL
              (SELECT a.id, o.symbol, a.name, a.kind, a.currency, a.created_at, false
               FROM portfolio.own_assets o JOIN portfolio.assets a ON a.id = o.asset_id
               WHERE o.owner_id = $owner ${later(
          SqlLiteral("o.symbol")
        )} ORDER BY o.symbol LIMIT $limit)
            ) AS usable ORDER BY symbol FETCH FIRST $limit ROWS WITH TIES"""
        .query[Asset]
        .run()
        .toList
    )
  }

  /**
    * The ones that `owner` means with these symbols: their own before a shared one.
    */
  def assetsBySymbol(owner: Subject, symbols: List[Symbol]): UIO[List[Asset]] =
    if (symbols.isEmpty) ZIO.succeed(Nil)
    else {
      val asked = symbols.map(symbol => symbol: String)
      database
        .readAs(owner)(
          // The last condition matters: the symbol of somebody else's asset in portfolio.assets is its id
          sql"""SELECT $AssetColumns FROM $AssetTables
                WHERE a.id IN (SELECT asset_id FROM portfolio.own_assets WHERE owner_id = $owner AND symbol = ANY($asked)
                               UNION ALL SELECT id FROM portfolio.assets WHERE symbol = ANY($asked))
                  AND (o.asset_id IS NULL OR o.owner_id = $owner)""".query[Asset].run().toList
        )
        .map(_.sortBy(_.shared).distinctBy(a => a.symbol: String))
    }

  /**
    * Those of `assetIds` that `owner` can use.
    */
  def assetsById(owner: Subject, assetIds: List[AssetId]): UIO[List[Asset]] =
    if (assetIds.isEmpty) ZIO.succeed(Nil)
    else database.readAs(owner)(MarketRepository.usableAssets(owner, assetIds))

  /**
    * Those of `assetIds` that all users share.
    */
  def sharedAmong(assetIds: List[AssetId]): UIO[Set[AssetId]] =
    database.transactWithoutUser(
      sql"""SELECT a.id FROM $AssetTables WHERE a.id = ANY($assetIds) AND o.asset_id IS NULL"""
        .query[AssetId]
        .run()
        .toSet
    )

  def isOwn(owner: Subject, assetId: AssetId): UIO[Boolean] =
    database.readAs(owner)(
      sql"SELECT asset_id FROM portfolio.own_assets WHERE asset_id = $assetId AND owner_id = $owner"
        .query[AssetId]
        .run()
        .nonEmpty
    )

  /**
    * Replaces an asset's categories under one taxonomy.
    */
  def classify(
      owner: Option[Subject],
      assetId: AssetId,
      taxonomy: Taxonomy,
      classifications: List[Classification]
  ): UIO[Unit] =
    database.transactForAsset(owner) {
      val _ =
        sql"DELETE FROM portfolio.classifications WHERE asset_id = $assetId AND taxonomy = $taxonomy".update
          .run()
      val _ = batchUpdate(classifications)(c =>
        sql"INSERT INTO portfolio.classifications (asset_id, taxonomy, category, weight_bps) VALUES ($c)".update
      )
    }

  def classifications(assetIds: List[AssetId]): UIO[List[Classification]] =
    if (assetIds.isEmpty) ZIO.succeed(Nil)
    else
      database.connectWithoutUser(
        sql"""SELECT asset_id, taxonomy, category, weight_bps FROM portfolio.classifications
              WHERE asset_id = ANY($assetIds) ORDER BY asset_id, taxonomy, category"""
          .query[Classification]
          .run()
          .toList
      )

  // In the same order every time, so that two uploads can't deadlock
  def upsertQuotes(owner: Option[Subject], quotes: List[Quote]): UIO[Unit] =
    database.transactForAsset(owner) {
      val _ = batchUpdate(quotes.sortBy(q => s"${q.assetId}${q.date}"))(q =>
        sql"""INSERT INTO portfolio.quotes (asset_id, quote_date, close) VALUES ($q)
              ON CONFLICT (asset_id, quote_date) DO UPDATE SET close = EXCLUDED.close""".update
      )
    }

  /**
    * What a `PriceTable` needs for the days of `period`: the quotes of those days, and each asset's
    * last one before them. Without the zeros at the end of a price: a long report multiplies with
    * each of them, which is much faster with few digits.
    */
  def quotes(assetIds: List[AssetId], period: Period): UIO[List[Quote]] =
    if (assetIds.isEmpty) ZIO.succeed(Nil)
    else
      database.connectWithoutUser(
        // All assets at once. The quotes of a day are next to each other in the table, those of an asset are not, so
        // asking for one asset after the other read the whole table again for each. The ones before the period come
        // first, so that an asset's quotes are nearly always in the order of their days, which saves sorting them
        sql"""SELECT previous.asset_id, previous.quote_date, trim_scale(previous.close) FROM unnest($assetIds) AS asset(id)
              CROSS JOIN LATERAL (
                SELECT asset_id, quote_date, close FROM portfolio.quotes
                WHERE asset_id = asset.id AND quote_date < ${period.from} ORDER BY quote_date DESC LIMIT 1
              ) AS previous
              UNION ALL
              SELECT asset_id, quote_date, trim_scale(close) FROM portfolio.quotes
              WHERE asset_id = ANY($assetIds) AND quote_date BETWEEN ${period.from} AND ${period.to}"""
          .query[Quote]
          .run()
          .toList
      )

  /**
    * What a `PriceTable` needs for each of these assets on its day: the last quote until then.
    */
  def quotesOn(assetDays: List[(AssetId, LocalDate)]): UIO[List[Quote]] =
    if (assetDays.isEmpty) ZIO.succeed(Nil)
    else {
      val (assetIds, days) = assetDays.unzip
      database.connectWithoutUser(
        sql"""SELECT DISTINCT latest.asset_id, latest.quote_date, latest.close
              FROM unnest($assetIds, $days) AS asked(asset_id, day)
              CROSS JOIN LATERAL (
                SELECT asset_id, quote_date, close FROM portfolio.quotes
                WHERE asset_id = asked.asset_id AND quote_date <= asked.day ORDER BY quote_date DESC LIMIT 1
              ) AS latest""".query[Quote].run().toList
      )
    }

  /**
    * Each asset's latest `perAsset` quotes on or before `date`.
    */
  def recentQuotes(assetIds: List[AssetId], date: LocalDate, perAsset: Int): UIO[List[Quote]] =
    if (assetIds.isEmpty) ZIO.succeed(Nil)
    else
      database.connectWithoutUser(
        sql"""SELECT q.asset_id, q.quote_date, q.close FROM portfolio.assets a
              CROSS JOIN LATERAL (
                SELECT asset_id, quote_date, close FROM portfolio.quotes
                WHERE asset_id = a.id AND quote_date <= $date ORDER BY quote_date DESC LIMIT $perAsset
              ) q
              WHERE a.id = ANY($assetIds)""".query[Quote].run().toList
      )

  /**
    * The assets `owner` follows, by symbol, and since when.
    */
  def watchlist(owner: Subject): UIO[List[(Asset, Instant)]] =
    database.readAs(owner)(
      sql"""SELECT $AssetColumns, w.added_at FROM $AssetTables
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
  def watch(owner: Subject, assetId: AssetId, at: Instant): UIO[Boolean] =
    database.transactAs(owner) {
      val exists =
        sql"""SELECT a.id FROM $AssetTables
              WHERE a.id = $assetId AND (o.asset_id IS NULL OR o.owner_id = $owner) FOR KEY SHARE OF a"""
          .query[AssetId]
          .run()
          .nonEmpty
      if (exists) {
        val _ =
          sql"""INSERT INTO portfolio.watchlist (owner_id, asset_id, added_at) VALUES ($owner, $assetId, $at)
                      ON CONFLICT DO NOTHING""".update.run()
      }
      exists
    }

  def unwatch(owner: Subject, assetId: AssetId): UIO[Boolean] =
    database.transactAs(owner)(
      sql"DELETE FROM portfolio.watchlist WHERE owner_id = $owner AND asset_id = $assetId".update
        .run() > 0
    )

  def upsertFxRates(fxQuotes: List[FxQuote]): UIO[Unit] =
    database.transactWithoutUser {
      val _ = batchUpdate(fxQuotes.sortBy(r => s"${r.from}${r.to}${r.date}"))(r =>
        sql"""INSERT INTO portfolio.fx_rates (from_ccy, to_ccy, rate_date, rate) VALUES ($r)
              ON CONFLICT (from_ccy, to_ccy, rate_date) DO UPDATE SET rate = EXCLUDED.rate""".update
      )
    }

  /**
    * To convert between `base` and each of `others` on the days of `period`: their rates in both
    * directions, and those between each of them and the euro, through which [[FxTable]] converts a
    * pair without a rate of its own.
    */
  def fxRates(base: CurrencyCode, others: List[CurrencyCode], period: Period): UIO[FxTable] = {
    val foreign = others.distinct.filterNot(_ == base)
    if (foreign.isEmpty) ZIO.succeed(FxTable(Nil, period))
    else {
      val currencies = (base :: CurrencyCode.EUR :: foreign).distinct
      val pairs      = List(base, CurrencyCode.EUR).distinct
        .flatMap(sourceCurrency =>
          currencies.flatMap(targetCurrency =>
            List(sourceCurrency -> targetCurrency, targetCurrency -> sourceCurrency)
          )
        )
      database
        .connectWithoutUser(FxRateQuery.ratesFor(FxRateQuery.PortfolioRates, pairs, period))
        .map(FxTable(_, period))
    }
  }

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

  // Written as in the index assets_shared_symbol_idx, which is only used for exactly this
  private val IsShared = SqlLiteral("symbol::text <> replace(id::text, '-', '')")

  // In the order of the fields of Asset
  private val AssetColumns = SqlLiteral(
    "a.id, coalesce(o.symbol, a.symbol), a.name, a.kind, a.currency, a.created_at, o.asset_id IS NULL"
  )

  /**
    * Those of `assetIds` that `owner` can use.
    */
  def usableAssets(owner: Subject, assetIds: List[AssetId])(using DbCon): List[Asset] =
    sql"""SELECT $AssetColumns FROM $AssetTables
          WHERE a.id = ANY($assetIds) AND (o.asset_id IS NULL OR o.owner_id = $owner)"""
      .query[Asset]
      .run()
      .toList

  /**
    * Adds all of them for `owner` alone, or refuses them; the transaction must then be rolled back.
    * Refused when the user has the symbol already, when all users share an asset with it, or when
    * they are more than one user may have: every report reads all of the user's.
    */
  def addOwn(owner: Subject, assets: List[Asset])(using DbTx): Either[PortfolioError, Unit] =
    if (assets.isEmpty) Right(())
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
      val symbols     = assets.map(a => a.symbol: String)
      val takenSymbol =
        sql"""SELECT symbol FROM portfolio.assets WHERE symbol = ANY($symbols)
              UNION ALL SELECT symbol FROM portfolio.own_assets WHERE owner_id = $owner AND symbol = ANY($symbols)"""
          .query[Symbol]
          .run()
          .headOption
      if (before + assets.size > MaxAssetsPerUser) Left(PortfolioError.TooManyAssets)
      else
        takenSymbol match {
          case Some(symbol) => Left(PortfolioError.DuplicateSymbol(symbol))
          case None         =>
            val _ = batchUpdate(assets)(a =>
              sql"""INSERT INTO portfolio.assets (id, symbol, name, kind, currency, created_at)
                    VALUES (${a.id}, replace(${a.id}::text, '-', ''), ${a.name}, ${a.kind}, ${a.currency}, ${a.createdAt})""".update
            )
            val _ = batchUpdate(assets)(a =>
              sql"INSERT INTO portfolio.own_assets (asset_id, owner_id, symbol) VALUES (${a.id}, $owner, ${a.symbol})".update
            )
            Right(())
        }
    }

  val layer: URLayer[UserDatabase, MarketRepository] = ZLayer.derive[MarketRepository]

}
