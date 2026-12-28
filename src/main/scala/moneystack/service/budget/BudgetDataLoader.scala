package moneystack.service.budget

import java.time.LocalDate

import zio.{Tag as _, *}

import moneystack.model.budget.*
import moneystack.model.money.{CurrencyCode, FxTable}
import moneystack.repository.budget.{
  CatalogRepository,
  EntryRepository,
  TransactionRepository,
  WalletRepository
}
import resourceserver.model.jose.Subject
import cats.syntax.all.*

/**
  * Loads what the reading services work on: the wallets a user can see, their categories and rates,
  * and the sums of their transactions, which the database adds up.
  */
final class BudgetDataLoader(
    wallets: WalletRepository,
    catalog: CatalogRepository,
    transactions: TransactionRepository,
    reports: EntryRepository
) {

  /**
    * The user's own wallets plus those shared with them.
    */
  def walletsOf(user: Subject): UIO[List[Wallet]] =
    wallets.owned(user).zipWith(wallets.sharedWith(user))(_ ++ _)

  /**
    * What the user sees, with the rates between their wallets and `currencies`.
    */
  def loadSnapshot(user: Subject, currencies: List[CurrencyCode]): UIO[BudgetSnapshot] =
    walletsOf(user).flatMap(wallets =>
      catalog
        .categoriesOf(wallets.map(_.ownerId).appended(user).distinct)
        .zipWithPar(catalog.rates(currencies ++ wallets.map(_.currency)))((categories, fxQuotes) =>
          BudgetSnapshot(wallets, categories, FxTable(fxQuotes))
        )
    )

  def balanceChanges(wallets: List[Wallet], asOf: LocalDate): UIO[Map[WalletId, Long]] =
    transactions.balanceChanges(wallets.map(_.id), asOf)

  def balanceChangesUntil(
      wallets: List[Wallet],
      days: List[LocalDate]
  ): UIO[List[(WalletId, LocalDate, Long)]] =
    transactions.balanceChangesUntil(wallets.map(_.id), days)

  def balanceChangesByDay(
      wallets: List[Wallet],
      from: LocalDate,
      asOf: LocalDate
  ): UIO[List[(WalletId, LocalDate, Long)]] =
    transactions.balanceChangesByDay(wallets.map(_.id), from, asOf)

  /**
    * The income and spending of `period` in `currency`, optionally limited to some of the wallets
    * in `budgetSnapshot`.
    */
  def entries(
      budgetSnapshot: BudgetSnapshot,
      period: Period,
      currency: CurrencyCode,
      by: EntryGroups,
      only: Option[List[WalletId]] = None
  ): IO[BudgetError, List[Entry]] =
    sums(budgetSnapshot, period, currency, by, only).map(_.map(_._2))

  /**
    * As [[entries]], for each transaction by itself, and with its id.
    */
  def entriesByTransaction(
      budgetSnapshot: BudgetSnapshot,
      period: Period,
      currency: CurrencyCode
  ): IO[BudgetError, List[(TransactionId, Entry)]] =
    sums(budgetSnapshot, period, currency, EntryGroups(EntryDays.Each, transactions = true), None)
      .map(_.collect { case (Some(id), entry) => id -> entry })

  private def sums(
      budgetSnapshot: BudgetSnapshot,
      period: Period,
      currency: CurrencyCode,
      by: EntryGroups,
      only: Option[List[WalletId]]
  ): IO[BudgetError, List[(Option[TransactionId], Entry)]] =
    reports
      .sums(chosenWalletIds(budgetSnapshot, only), period, currency, by)
      .flatMap(foundEntrySums =>
        ZIO.fromEither(
          foundEntrySums
            .traverse(s => s.convertedTo(currency, budgetSnapshot.fx).map(s.transaction -> _))
        )
      )

  private def chosenWalletIds(
      budgetSnapshot: BudgetSnapshot,
      only: Option[List[WalletId]]
  ): List[WalletId] =
    budgetSnapshot.wallets.map(_.id).filter(id => only.forall(_.contains(id)))

  /**
    * How many transactions are behind the entries of each day.
    */
  def transactionCounts(
      budgetSnapshot: BudgetSnapshot,
      period: Period,
      only: Option[List[WalletId]] = None
  ): UIO[Map[LocalDate, Int]] =
    reports.transactionCounts(chosenWalletIds(budgetSnapshot, only), period)

  /**
    * Tagged transfers as spending from the wallet they leave, for a tag analysis that counts money
    * moved to savings. Only transfers out of a wallet the user sees count, so one between two of
    * them counts once.
    */
  def taggedTransfers(
      budgetSnapshot: BudgetSnapshot,
      period: Period,
      currency: CurrencyCode
  ): IO[BudgetError, List[Entry]] =
    reports
      .taggedTransfers(chosenWalletIds(budgetSnapshot, None), period, currency)
      .flatMap(found => ZIO.fromEither(found.traverse(_.convertedTo(currency, budgetSnapshot.fx))))

  def largestExpense(
      budgetSnapshot: BudgetSnapshot,
      period: Period,
      currency: CurrencyCode
  ): IO[BudgetError, Option[TransactionId]] =
    reports
      .largestExpenses(chosenWalletIds(budgetSnapshot, None), period, currency)
      .flatMap(foundLargestExpenses =>
        ZIO.fromEither(
          foundLargestExpenses
            .traverse(e =>
              Reports
                .convert(budgetSnapshot.fx, e.amountMinor, e.currency, currency, e.date)
                .map(e.id -> _)
            )
            .map(_.maxByOption(_._2).map(_._1))
        )
      )

  def objectiveSums(budgetSnapshot: BudgetSnapshot): UIO[Map[ObjectiveId, List[ObjectiveSum]]] =
    reports.objectiveSums(chosenWalletIds(budgetSnapshot, None)).map(_.groupBy(_.objectiveId))

  def paidOccurrences(
      budgetSnapshot: BudgetSnapshot,
      period: Period
  ): UIO[Set[(RecurringTransactionId, LocalDate)]] =
    reports.paidOccurrences(chosenWalletIds(budgetSnapshot, None), period)

  /**
    * These transactions, newest first.
    */
  def newestFirst(transactionIds: List[TransactionId]): UIO[List[Transaction]] =
    transactions.byIds(transactionIds.distinct).map(_.sortBy(t => (t.date, t.createdAt)).reverse)

  /**
    * The days `user` recorded anything in a wallet they can see.
    */
  def loggedDays(user: Subject): UIO[Set[LocalDate]] =
    walletsOf(user).flatMap(wallets => transactions.loggedDays(wallets.map(_.id), user))

  /**
    * The tags `user` made.
    */
  def tags(user: Subject): UIO[List[Tag]] = catalog.tags(user)

}

object BudgetDataLoader {

  val layer: URLayer[
    WalletRepository & CatalogRepository & TransactionRepository & EntryRepository,
    BudgetDataLoader
  ] =
    ZLayer.derive[BudgetDataLoader]

}
