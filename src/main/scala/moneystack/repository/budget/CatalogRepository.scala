package moneystack.repository.budget

import zio.{Tag as _, *}

import moneystack.model.budget.*
import moneystack.model.money.{CurrencyCode, FxQuote, FxTable}
import moneystack.model.Period
import moneystack.repository.codecs.budget.given
import moneystack.repository.codecs.given
import moneystack.repository.money.FxRateQuery
import resourceserver.infra.PostgresDatabase
import resourceserver.model.jose.Subject
import com.augustnagro.magnum.*

/**
  * Categories, payees, tags and exchange rates.
  */
final class CatalogRepository(database: PostgresDatabase) {

  private val CategoryColumns = SqlLiteral(
    "id, owner_id, name, kind, parent_id, colour, archived, default_tags"
  )

  private val PayeeColumns = SqlLiteral("id, owner_id, name, aliases, default_category_id")
  private val TagColumns   = SqlLiteral("id, owner_id, name, target_pct")

  def createCategory(category: Category): UIO[Category] =
    database.connectOrDie(
      sql"INSERT INTO budget.categories ($CategoryColumns) VALUES ($category) RETURNING $CategoryColumns"
        .returning[Category]
        .run()
        .head
    )

  /**
    * Inserts those of `categories` the owner has no category of that kind and name for, in one
    * transaction.
    */
  def ensureCategories(categories: List[Category]): UIO[Unit] =
    database.transactOrDie(
      categories.foreach(c =>
        sql"INSERT INTO budget.categories ($CategoryColumns) VALUES ($c) ON CONFLICT (owner_id, kind, name) DO NOTHING".update
          .run()
      )
    )

  def categories(owner: Subject): UIO[List[Category]] = categoriesOf(List(owner))

  /**
    * The categories of all of `owners`, in one query rather than one per owner.
    */
  def categoriesOf(owners: List[Subject]): UIO[List[Category]] =
    database.connectOrDie(
      sql"SELECT $CategoryColumns FROM budget.categories WHERE owner_id = ANY($owners) ORDER BY owner_id, kind, name"
        .query[Category]
        .run()
        .toList
    )

  /**
    * Those of `categoryIds` that belong to one of `owners`.
    */
  def categoriesAmong(owners: List[Subject], categoryIds: List[CategoryId]): UIO[List[Category]] =
    database.connectOrDie(
      sql"SELECT $CategoryColumns FROM budget.categories WHERE id = ANY($categoryIds) AND owner_id = ANY($owners)"
        .query[Category]
        .run()
        .toList
    )

  def setCategoryArchived(
      owner: Subject,
      categoryId: CategoryId,
      archived: Boolean
  ): UIO[Option[Category]] =
    database.connectOrDie(
      sql"UPDATE budget.categories SET archived = $archived WHERE id = $categoryId AND owner_id = $owner RETURNING $CategoryColumns"
        .returning[Category]
        .run()
        .headOption
    )

  /**
    * Sets the category's default tags; with `apply` it also adds them to `owner`'s transactions and
    * splits in the category that lack one. Answers how many transactions changed; `None` if `owner`
    * has no such category.
    */
  def setDefaultTags(
      owner: Subject,
      categoryId: CategoryId,
      tagIds: List[TagId],
      apply: Boolean
  ): UIO[Option[(Category, Int)]] =
    database.transactOrDie {
      sql"UPDATE budget.categories SET default_tags = $tagIds WHERE id = $categoryId AND owner_id = $owner RETURNING $CategoryColumns"
        .returning[Category]
        .run()
        .headOption
        .map { c =>
          if (!apply || tagIds.isEmpty) (c, 0)
          else {
            // At most MaxPerItem on each, or calls with other tags every time would add more and more
            val whole = sql"""UPDATE budget.transactions
                              SET tags = (tags || ARRAY(SELECT x FROM unnest($tagIds) AS x WHERE x <> ALL (tags)))[1:${Tag.MaxPerItem}]
                              WHERE category_id = $categoryId AND owner_id = $owner AND NOT tags @> $tagIds
                                AND cardinality(tags) < ${Tag.MaxPerItem}""".update
              .run()
            val splitTransactionIds = sql"""UPDATE budget.transaction_splits s
                              SET tags = (s.tags || ARRAY(SELECT x FROM unnest($tagIds) AS x WHERE x <> ALL (s.tags)))[1:${Tag.MaxPerItem}]
                              FROM budget.transactions t
                              WHERE t.id = s.transaction_id AND t.owner_id = $owner AND s.category_id = $categoryId
                                AND NOT (s.tags || t.tags) @> $tagIds AND cardinality(s.tags) < ${Tag.MaxPerItem}
                              RETURNING s.transaction_id""".returning[TransactionId].run()
            (c, whole + splitTransactionIds.distinct.size)
          }
        }
    }

  def createPayee(payee: Payee): UIO[Payee] =
    database.connectOrDie(
      sql"INSERT INTO budget.payees ($PayeeColumns) VALUES ($payee) RETURNING $PayeeColumns"
        .returning[Payee]
        .run()
        .head
    )

  def payees(owner: Subject): UIO[List[Payee]] =
    database.connectOrDie(
      sql"SELECT $PayeeColumns FROM budget.payees WHERE owner_id = $owner ORDER BY name"
        .query[Payee]
        .run()
        .toList
    )

  /**
    * Those of `payeeIds` that belong to one of `owners`.
    */
  def payeesAmong(owners: List[Subject], payeeIds: List[PayeeId]): UIO[List[Payee]] =
    database.connectOrDie(
      sql"SELECT $PayeeColumns FROM budget.payees WHERE id = ANY($payeeIds) AND owner_id = ANY($owners)"
        .query[Payee]
        .run()
        .toList
    )

  def updatePayee(payee: Payee): UIO[Option[Payee]] =
    database.connectOrDie(
      sql"""UPDATE budget.payees SET ($PayeeColumns) = ($payee) WHERE id = ${payee.id} AND owner_id = ${payee.ownerId}
            RETURNING $PayeeColumns""".returning[Payee].run().headOption
    )

  def createTag(tag: Tag): UIO[Tag] =
    database.connectOrDie(
      sql"INSERT INTO budget.tags ($TagColumns) VALUES ($tag) RETURNING $TagColumns"
        .returning[Tag]
        .run()
        .head
    )

  def tags(owner: Subject): UIO[List[Tag]] =
    database.connectOrDie(
      sql"SELECT $TagColumns FROM budget.tags WHERE owner_id = $owner ORDER BY name"
        .query[Tag]
        .run()
        .toList
    )

  /**
    * Those of `tagIds` that belong to one of `owners`.
    */
  def tagsAmong(owners: List[Subject], tagIds: List[TagId]): UIO[List[Tag]] =
    database.connectOrDie(
      sql"SELECT $TagColumns FROM budget.tags WHERE id = ANY($tagIds) AND owner_id = ANY($owners)"
        .query[Tag]
        .run()
        .toList
    )

  /**
    * `None` if `owner` has no such tag.
    */
  def setTagTarget(owner: Subject, tagId: TagId, pct: Option[BigDecimal]): UIO[Option[Tag]] =
    database.connectOrDie(
      sql"UPDATE budget.tags SET target_pct = $pct WHERE id = $tagId AND owner_id = $owner RETURNING $TagColumns"
        .returning[Tag]
        .run()
        .headOption
    )

  // In the same order every time, so that two uploads can't deadlock
  def upsertRates(fxQuotes: List[FxQuote]): UIO[Unit] =
    database.transactOrDie(
      fxQuotes
        .sortBy(r => s"${r.from}${r.to}${r.date}")
        .foreach(r =>
          sql"""INSERT INTO budget.fx_rates (from_ccy, to_ccy, rate_date, rate) VALUES ($r)
              ON CONFLICT (from_ccy, to_ccy, rate_date) DO UPDATE SET rate = EXCLUDED.rate""".update
            .run()
        )
    )

  /**
    * The rates between any two of `currencies`, and between each and the euro, through which
    * [[FxTable]] converts a pair without a rate of its own.
    */
  def rates(currencies: List[CurrencyCode], period: Period): UIO[FxTable] =
    if (currencies.distinct.sizeIs < 2) ZIO.succeed(FxTable(Nil, period))
    else {
      val withEuro = (CurrencyCode.EUR :: currencies).distinct
      database
        .connectOrDie(
          FxRateQuery.ratesFor(
            FxRateQuery.BudgetRates,
            withEuro.flatMap(from => withEuro.map(from -> _)),
            period
          )
        )
        .map(FxTable(_, period))
    }

}

object CatalogRepository {
  val layer: URLayer[PostgresDatabase, CatalogRepository] = ZLayer.derive[CatalogRepository]
}
