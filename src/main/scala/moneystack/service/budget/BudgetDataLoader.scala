package moneystack.service.budget

import java.time.LocalDate

import zio.{Tag as _, *}

import moneystack.model.budget.*
import moneystack.model.error.BudgetError
import moneystack.model.money.{CurrencyCode, FxTable}
import moneystack.model.Period
import moneystack.repository.budget.{
  BudgetAccountRepository,
  CatalogRepository,
  EntryRepository,
  TransactionRepository
}
import resourceserver.model.jose.Subject
import cats.syntax.all.*

/**
  * Loads what the reading services work on: the accounts a user can see, their categories and
  * rates, and the sums of their transactions, which the database adds up.
  */
final class BudgetDataLoader(
    budgetAccounts: BudgetAccountRepository,
    catalog: CatalogRepository,
    transactions: TransactionRepository,
    reports: EntryRepository
) {

  /**
    * The user's own accounts plus those shared with them.
    */
  def budgetAccountsOf(user: Subject): UIO[List[BudgetAccount]] =
    budgetAccounts.visibleTo(user)

  /**
    * What the user sees, with the rates between their accounts and `currencies` on the days of
    * `period`. Reports that only need totals can omit the category catalogue.
    */
  def loadSnapshot(
      user: Subject,
      currencies: List[CurrencyCode],
      period: Period,
      includeCategories: Boolean = true
  ): UIO[BudgetSnapshot] =
    budgetAccountsOf(user).flatMap { accounts =>
      val rates = catalog.rates(currencies ++ accounts.map(_.currency), period)
      if (includeCategories)
        catalog
          .categoriesOf(user, accounts.map(_.ownerId).appended(user).distinct)
          .zipWithPar(rates)((categories, fx) => BudgetSnapshot(user, accounts, categories, fx))
      else rates.map(fx => BudgetSnapshot(user, accounts, Nil, fx))
    }

  def balanceChanges(
      user: Subject,
      budgetAccounts: List[BudgetAccount],
      asOf: LocalDate
  ): UIO[Map[BudgetAccountId, Long]] =
    transactions.balanceChanges(user, budgetAccounts.map(_.id), asOf)

  def balanceChangesUntil(
      user: Subject,
      budgetAccounts: List[BudgetAccount],
      days: List[LocalDate]
  ): UIO[List[(BudgetAccountId, LocalDate, Long)]] =
    transactions.balanceChangesUntil(user, budgetAccounts.map(_.id), days)

  def balanceChangesByDay(
      user: Subject,
      budgetAccounts: List[BudgetAccount],
      from: LocalDate,
      asOf: LocalDate
  ): UIO[List[(BudgetAccountId, LocalDate, Long)]] =
    transactions.balanceChangesByDay(user, budgetAccounts.map(_.id), from, asOf)

  /**
    * The income and spending of `period` in `currency`, optionally limited to some of the accounts
    * in `budgetSnapshot`.
    */
  def entries(
      budgetSnapshot: BudgetSnapshot,
      period: Period,
      currency: CurrencyCode,
      by: EntryGroups,
      only: Option[List[BudgetAccountId]] = None
  ): IO[BudgetError, List[Entry]] =
    sums(budgetSnapshot, period, currency, by, only).map(_.map((_, entry) => entry))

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
      only: Option[List[BudgetAccountId]]
  ): IO[BudgetError, List[(Option[TransactionId], Entry)]] =
    reports
      .sums(budgetSnapshot.user, chosenBudgetAccountIds(budgetSnapshot, only), period, currency, by)
      .flatMap(foundEntrySums =>
        ZIO.fromEither(
          foundEntrySums
            .traverse(s => s.convertedTo(currency, budgetSnapshot.fx).map(s.transaction -> _))
        )
      )

  private def chosenBudgetAccountIds(
      budgetSnapshot: BudgetSnapshot,
      only: Option[List[BudgetAccountId]]
  ): List[BudgetAccountId] =
    budgetSnapshot.budgetAccounts.map(_.id).filter(id => only.forall(_.contains(id)))

  /**
    * As [[EntryRepository.pivotSums]], converted.
    */
  def pivotAmounts(
      budgetSnapshot: BudgetSnapshot,
      period: Period,
      categoryKind: CategoryKind,
      currency: CurrencyCode,
      line: Option[PivotDimension],
      column: Option[PivotDimension],
      only: Option[List[BudgetAccountId]]
  ): IO[BudgetError, List[PivotAmount]] =
    reports
      .pivotSums(
        budgetSnapshot.user,
        chosenBudgetAccountIds(budgetSnapshot, only),
        period,
        categoryKind,
        currency,
        line,
        column
      )
      .someOrFail(Pivots.tooLarge)
      .flatMap(pivotSums =>
        ZIO.fromEither(pivotSums.traverse(_.convertedTo(currency, budgetSnapshot.fx)))
      )

  /**
    * The names of these payees and tags, if somebody made them whose account the user sees.
    */
  def namesOf(
      budgetSnapshot: BudgetSnapshot,
      payeeIds: List[PayeeId],
      tagIds: List[TagId]
  ): UIO[Map[String, String]] = {
    val owners = budgetSnapshot.budgetAccounts.map(_.ownerId).distinct
    for {
      payees <-
        ZIO.when(payeeIds.nonEmpty)(catalog.payeesAmong(budgetSnapshot.user, owners, payeeIds))
      tags <- ZIO.when(tagIds.nonEmpty)(catalog.tagsAmong(budgetSnapshot.user, owners, tagIds))
    } yield (payees.toList.flatten.map(payee => payee.id.value.toString -> (payee.name: String)) ++
      tags.toList.flatten.map(tag => tag.id.value.toString -> (tag.name: String))).toMap
  }

  /**
    * How many transactions are behind the entries of each day.
    */
  def transactionCounts(
      budgetSnapshot: BudgetSnapshot,
      period: Period,
      only: Option[List[BudgetAccountId]] = None
  ): UIO[Map[LocalDate, Int]] =
    reports.transactionCounts(
      budgetSnapshot.user,
      chosenBudgetAccountIds(budgetSnapshot, only),
      period
    )

  /**
    * Tagged transfers as spending from the account they leave, for a tag analysis that counts money
    * moved to savings. Only transfers out of an account the user sees count, so one between two of
    * them counts once.
    */
  def taggedTransfers(
      budgetSnapshot: BudgetSnapshot,
      period: Period,
      currency: CurrencyCode
  ): IO[BudgetError, List[Entry]] =
    reports
      .taggedTransfers(
        budgetSnapshot.user,
        chosenBudgetAccountIds(budgetSnapshot, None),
        period,
        currency
      )
      .flatMap(found => ZIO.fromEither(found.traverse(_.convertedTo(currency, budgetSnapshot.fx))))

  def largestExpense(
      budgetSnapshot: BudgetSnapshot,
      period: Period,
      currency: CurrencyCode
  ): IO[BudgetError, Option[TransactionId]] =
    reports
      .largestExpenses(
        budgetSnapshot.user,
        chosenBudgetAccountIds(budgetSnapshot, None),
        period,
        currency
      )
      .flatMap(foundLargestExpenses =>
        ZIO.fromEither(
          foundLargestExpenses
            .traverse(e =>
              Reports
                .convert(budgetSnapshot.fx, e.amountMinor, e.currency, currency, e.date)
                .map(e.id -> _)
            )
            .map(
              _.maxByOption((_, amountMinor) => amountMinor)
                .map((transactionId, _) => transactionId)
            )
        )
      )

  /**
    * What was moved for each objective, and the rates to convert it to `currencies`.
    */
  def objectiveSums(
      user: Subject,
      currencies: List[CurrencyCode]
  ): UIO[(Map[ObjectiveId, List[ObjectiveSum]], FxTable)] =
    for {
      visible       <- budgetAccountsOf(user)
      objectiveSums <- reports.objectiveSums(user, visible.map(_.id))
      // Any day at all, so only the sums say for which days
      period  <- ZIO.succeed(Period.around(objectiveSums.flatMap(_.rateDay)))
      fxTable <- period.fold(ZIO.succeed(FxTable.empty))(
                   catalog.rates(currencies ++ objectiveSums.map(_.currency), _)
                 )
    } yield (objectiveSums.groupBy(_.objectiveId), fxTable)

  def paidOccurrences(
      budgetSnapshot: BudgetSnapshot,
      period: Period
  ): UIO[Set[(RecurringTransactionId, LocalDate)]] =
    reports.paidOccurrences(
      budgetSnapshot.user,
      chosenBudgetAccountIds(budgetSnapshot, None),
      period
    )

  /**
    * These transactions, newest first.
    */
  def newestFirst(user: Subject, transactionIds: List[TransactionId]): UIO[List[Transaction]] =
    transactions
      .byIds(user, transactionIds.distinct)
      .map(_.sortBy(t => (t.date, t.createdAt)).reverse)

  /**
    * The days `user` recorded anything in an account they can see.
    */
  def loggedDays(user: Subject): UIO[Set[LocalDate]] =
    budgetAccountsOf(user).flatMap(budgetAccounts =>
      transactions.loggedDays(budgetAccounts.map(_.id), user)
    )

  /**
    * The tags `user` made.
    */
  def tags(user: Subject): UIO[List[Tag]] = catalog.tags(user)

}

object BudgetDataLoader {

  val layer: URLayer[
    BudgetAccountRepository & CatalogRepository & TransactionRepository & EntryRepository,
    BudgetDataLoader
  ] =
    ZLayer.derive[BudgetDataLoader]

}
