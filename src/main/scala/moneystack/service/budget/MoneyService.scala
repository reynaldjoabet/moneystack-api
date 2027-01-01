package moneystack.service.budget

import java.time.LocalDate

import zio.{Tag as _, *}

import moneystack.http.request.budget.{
  CreateBudgetAccountRequest,
  CreateCategoryRequest,
  CreatePayeeRequest,
  CreateRuleRequest,
  Filter,
  SaveTransactionRequest
}
import moneystack.http.response.budget.{
  BudgetAccountView,
  BulkTransfer,
  DefaultTags,
  LinkedTransfers,
  RejectedTransfer,
  Review,
  RuleRun,
  TransactionImportReport
}
import moneystack.model.{Period, StorageUnits, Title}
import moneystack.model.budget.*
import moneystack.model.error.BudgetError
import moneystack.model.money.FxQuote
import moneystack.repository.budget.{
  BudgetAccountRepository,
  BudgetPlanRepository,
  CatalogRepository,
  ImportRepository,
  TransactionRepository
}
import resourceserver.model.jose.Subject
import BudgetChecks.*

/**
  * Day-to-day money: accounts (with read-only household sharing), categories, payees, tags,
  * exchange rates, transactions with payee matching and automation rules, and CSV import/export.
  * Owners write; members of a shared account only read it.
  */
final class MoneyService(
    budgetAccountRepository: BudgetAccountRepository,
    catalog: CatalogRepository,
    transactionRepository: TransactionRepository,
    plans: BudgetPlanRepository,
    importRepository: ImportRepository
) {

  private val accountsCatalog =
    BudgetAccountCatalogService(budgetAccountRepository, catalog)

  private val transfersReview =
    BudgetTransferReviewService(
      budgetAccountRepository,
      catalog,
      transactionRepository,
      importRepository,
      accountsCatalog
    )

  private val rulesAndImports =
    BudgetRuleImportService(
      budgetAccountRepository,
      catalog,
      transactionRepository,
      plans,
      importRepository,
      accountsCatalog,
      ownedBy
    )

  // ---- accounts & catalogue ----

  def budgetAccounts(user: Subject): UIO[List[BudgetAccountView]] =
    accountsCatalog.budgetAccounts(user)

  def createBudgetAccount(
      owner: Subject,
      createBudgetAccountRequest: CreateBudgetAccountRequest
  ): UIO[BudgetAccount] =
    accountsCatalog.createBudgetAccount(owner, createBudgetAccountRequest)

  def setBudgetAccountArchived(
      owner: Subject,
      budgetAccountId: BudgetAccountId,
      archived: Boolean
  ): UIO[Option[BudgetAccount]] =
    accountsCatalog.setBudgetAccountArchived(owner, budgetAccountId, archived)

  def shareBudgetAccount(
      owner: Subject,
      budgetAccountId: BudgetAccountId,
      member: Subject
  ): IO[BudgetError, Unit] =
    accountsCatalog.shareBudgetAccount(owner, budgetAccountId, member)

  def invitations(user: Subject): UIO[List[BudgetAccountInvitation]] =
    accountsCatalog.invitations(user)

  def acceptInvitation(user: Subject, budgetAccountId: BudgetAccountId): IO[BudgetError, Unit] =
    accountsCatalog.acceptInvitation(user, budgetAccountId)

  def unshareBudgetAccount(
      user: Subject,
      budgetAccountId: BudgetAccountId,
      member: Subject
  ): IO[BudgetError, Unit] =
    accountsCatalog.unshareBudgetAccount(user, budgetAccountId, member)

  def categories(owner: Subject): UIO[List[Category]] = accountsCatalog.categories(owner)

  def createCategory(
      owner: Subject,
      createCategoryRequest: CreateCategoryRequest
  ): IO[BudgetError, Category] =
    accountsCatalog.createCategory(owner, createCategoryRequest)

  def setCategoryArchived(
      owner: Subject,
      categoryId: CategoryId,
      archived: Boolean
  ): UIO[Option[Category]] =
    accountsCatalog.setCategoryArchived(owner, categoryId, archived)

  def setDefaultTags(
      owner: Subject,
      categoryId: CategoryId,
      tagIds: List[TagId],
      apply: Boolean
  ): IO[BudgetError, DefaultTags] =
    accountsCatalog.setDefaultTags(owner, categoryId, tagIds, apply)

  def payees(owner: Subject): UIO[List[Payee]] = accountsCatalog.payees(owner)

  def createPayee(owner: Subject, createPayeeRequest: CreatePayeeRequest): IO[BudgetError, Payee] =
    accountsCatalog.createPayee(owner, createPayeeRequest)

  def tags(owner: Subject): UIO[List[Tag]] = accountsCatalog.tags(owner)

  def createTag(owner: Subject, name: Title): UIO[Tag] = accountsCatalog.createTag(owner, name)

  def setTagTarget(owner: Subject, tagId: TagId, pct: Option[BigDecimal]): IO[BudgetError, Tag] =
    accountsCatalog.setTagTarget(owner, tagId, pct)

  def addRates(fxQuotes: List[FxQuote]): IO[BudgetError, Int] = accountsCatalog.addRates(fxQuotes)

  // ---- transactions ----

  def transactions(user: Subject, filter: Filter): IO[BudgetError, List[Transaction]] =
    for {
      budgetAccounts  <- accountsCatalog.accessibleBudgetAccounts(user)
      visible          = budgetAccounts.map(_.id)
      period           = Period(filter.from, filter.to)
      transactionQuery = TransactionQuery(
                           user,
                           filter.budgetAccount.fold(visible)(id => visible.filter(_ == id)),
                           visible,
                           period,
                           filter.category,
                           filter.search.flatMap(TransactionSearch.parse),
                           filter.tags,
                           filter.excludedTags,
                           filter.minAmountMinor,
                           filter.maxAmountMinor,
                           Nil,
                           filter.limit
                         )
      targetCurrency = filter.currency.filter(_ =>
                         filter.minAmountMinor.isDefined || filter.maxAmountMinor.isDefined
                       )
      foreign =
        targetCurrency.fold(Nil)(to =>
          budgetAccounts.filter(_.currency != to).groupMap(_.currency)(_.id).toList
        )
      fxTable <-
        catalog.rates(targetCurrency.toList ++ foreign.map((currency, _) => currency), period)
      converted = targetCurrency.toList.flatMap(toCurrency =>
                    foreign.map((from, ids) =>
                      (
                        from,
                        ids,
                        AmountLimits(
                          fxTable,
                          from,
                          toCurrency,
                          period,
                          transactionQuery.min,
                          transactionQuery.max
                        )
                      )
                    )
                  )
      _ <- ZIO.foreachDiscard(converted) {
             case (from, ids, None) =>
               transactionRepository
                 .exists(user, transactionQuery, ids)
                 .flatMap(some =>
                   check(!some, BudgetError.MissingFxRate(from, targetCurrency.getOrElse(from)))
                 )
             case _ => ZIO.unit
           }
      foundTransactions <- transactionRepository.page(
                             user,
                             transactionQuery.copy(converted =
                               converted.flatMap((_, ids, limits) => limits.map(ids -> _))
                             )
                           )
    } yield foundTransactions.map(_.seenBy(user, visible.toSet))

  private def ownedBy(
      owner: Subject,
      saveTransactionRequest: Option[SaveTransactionRequest]
  ): UIO[OwnedEntities] =
    for {
      budgetAccounts       <- budgetAccountRepository.owned(owner)
      categories           <- catalog.categories(owner)
      payees               <- catalog.payees(owner)
      tags                 <- catalog.tags(owner)
      objectives           <- plans.objectives(owner)
      rules                <- plans.rules(owner)
      refundedTransactions <-
        transactionRepository.byIds(
          owner,
          saveTransactionRequest.fold(Nil)(TransactionDrafts.refunded)
        )
      budgets <- if (saveTransactionRequest.exists(_.excludedBudgets.exists(_.nonEmpty)))
                   plans.budgets(owner)
                 else ZIO.succeed(Nil)
    } yield OwnedEntities(
      budgetAccounts,
      categories,
      payees,
      tags,
      objectives,
      rules,
      refundedTransactions,
      budgets.map(_.id).toSet
    )

  private def draft(
      owner: Subject,
      saveTransactionRequest: SaveTransactionRequest
  ): IO[BudgetError, Transaction] =
    for {
      id            <- newId
      now           <- Clock.instant
      ownedEntities <- ownedBy(owner, Some(saveTransactionRequest))
      transaction   <-
        ZIO.fromEither(
          TransactionDrafts
            .transaction(
              owner,
              TransactionId.assume(id),
              saveTransactionRequest,
              ownedEntities,
              now,
              None
            )
        )
    } yield transaction

  def checkTransaction(
      owner: Subject,
      saveTransactionRequest: SaveTransactionRequest
  ): IO[BudgetError, Unit] =
    draft(owner, saveTransactionRequest).unit

  def addTransaction(
      owner: Subject,
      saveTransactionRequest: SaveTransactionRequest
  ): IO[BudgetError, Transaction] =
    draft(owner, saveTransactionRequest).flatMap(transactionRepository.insert)

  def updateTransaction(
      owner: Subject,
      transactionId: TransactionId,
      saveTransactionRequest: SaveTransactionRequest
  ): IO[BudgetError, Transaction] =
    for {
      old           <- transfersReview.findOwned(owner, transactionId)
      now           <- Clock.instant
      ownedEntities <- ownedBy(owner, Some(saveTransactionRequest))
      transaction   <-
        ZIO.fromEither(
          TransactionDrafts
            .transaction(
              owner,
              transactionId,
              saveTransactionRequest,
              ownedEntities,
              now,
              Some(old)
            )
        )
      savedTransaction <-
        transactionRepository
          .replace(owner, transaction)
          .someOrFail(BudgetError.TransactionNotFound(transactionId))
    } yield savedTransaction

  def setExcludeFromStats(
      owner: Subject,
      transactionIds: List[TransactionId],
      excluded: Boolean
  ): IO[BudgetError, Int] =
    for {
      _              <- transfersReview.checkBulkSize(transactionIds)
      budgetAccounts <- budgetAccountRepository.owned(owner)
      changed        <- transactionRepository.setExcludeFromStats(
                   owner,
                   transactionIds.distinct,
                   budgetAccounts.map(_.id),
                   excluded
                 )
    } yield changed

  // ---- review, transfers, trash & imports ----

  def review(owner: Subject, limit: Int): UIO[Review] = transfersReview.review(owner, limit)

  def markReviewed(owner: Subject, transactionIds: List[TransactionId]): IO[BudgetError, Int] =
    transfersReview.markReviewed(owner, transactionIds)

  def refundSuggestions(
      owner: Subject,
      transactionId: TransactionId,
      limit: Int
  ): IO[BudgetError, List[Transaction]] =
    transfersReview.refundSuggestions(owner, transactionId, limit)

  def transferSuggestions(
      owner: Subject,
      period: Period,
      minScore: Int,
      limit: Int
  ): UIO[List[TransferMatch]] =
    transfersReview.transferSuggestions(owner, period, minScore, limit)

  def linkTransfers(
      owner: Subject,
      transferPairs: List[TransferPair]
  ): IO[BudgetError, LinkedTransfers] =
    transfersReview.linkTransfers(owner, transferPairs)

  def rejectTransfers(owner: Subject, transferPairs: List[TransferPair]): IO[BudgetError, Int] =
    transfersReview.rejectTransfers(owner, transferPairs)

  def rejectedTransfers(owner: Subject): UIO[List[RejectedTransfer]] =
    transfersReview.rejectedTransfers(owner)

  def restoreRejected(owner: Subject, pair: TransferPair): IO[BudgetError, Unit] =
    transfersReview.restoreRejected(owner, pair)

  def convertToTransfers(
      owner: Subject,
      transactionIds: List[TransactionId],
      budgetAccountId: BudgetAccountId,
      dryRun: Boolean
  ): IO[BudgetError, BulkTransfer] =
    transfersReview.convertToTransfers(owner, transactionIds, budgetAccountId, dryRun)

  def deleteTransaction(owner: Subject, transactionId: TransactionId): IO[BudgetError, Unit] =
    transfersReview.deleteTransaction(owner, transactionId)

  def trash(owner: Subject): UIO[List[TrashedTransaction]] = transfersReview.trash(owner)

  def restoreTransaction(
      owner: Subject,
      transactionId: TransactionId
  ): IO[BudgetError, Transaction] =
    transfersReview.restoreTransaction(owner, transactionId)

  def emptyTrash(owner: Subject): UIO[Int] = transfersReview.emptyTrash(owner)

  def imports(owner: Subject): UIO[List[ImportRecord]] = transfersReview.imports(owner)

  def undoImport(owner: Subject, importId: ImportId): IO[BudgetError, Int] =
    transfersReview.undoImport(owner, importId)

  // ---- rules & statement files ----

  def rules(owner: Subject): UIO[List[Rule]] = rulesAndImports.rules(owner)

  def createRule(owner: Subject, createRuleRequest: CreateRuleRequest): IO[BudgetError, Rule] =
    rulesAndImports.createRule(owner, createRuleRequest)

  def deleteRule(owner: Subject, ruleId: RuleId): IO[BudgetError, Unit] =
    rulesAndImports.deleteRule(owner, ruleId)

  def runRuleOnHistory(owner: Subject, ruleId: RuleId, apply: Boolean): IO[BudgetError, RuleRun] =
    rulesAndImports.runRuleOnHistory(owner, ruleId, apply)

  def importStatement(
      owner: Subject,
      budgetAccountId: BudgetAccountId,
      statement: String,
      dryRun: Boolean,
      statementFormat: StatementFormat = StatementFormat.Csv,
      dateOrder: Option[DateOrder] = None
  ): IO[BudgetError, TransactionImportReport] =
    rulesAndImports.importStatement(
      owner,
      budgetAccountId,
      statement,
      dryRun,
      statementFormat,
      dateOrder
    )

  def bankTransactions(
      owner: Subject,
      budgetAccountId: BudgetAccountId,
      statementRows: List[StatementRow]
  ): IO[BudgetError, List[Transaction]] =
    rulesAndImports.bankTransactions(owner, budgetAccountId, statementRows)

  def exportCsv(user: Subject, from: LocalDate, to: LocalDate): IO[BudgetError, String] =
    rulesAndImports.exportCsv(user, from, to)

}

object MoneyService {

  private[budget] val RefundMonths = 6L

  val MaxBulk = 1000

  val MaxPairs = 200

  val MaxExport: StorageUnits = StorageUnits(25000L)

  val MaxRejectedListed = 500

  val MaxRejectedKept = 10000

  val DefaultCategories: List[(String, CategoryKind)] =
    List(
      "Groceries",
      "Dining",
      "Transport",
      "Shopping",
      "Bills & Utilities",
      "Housing",
      "Entertainment",
      "Health",
      "Travel",
      "Education",
      "Gifts",
      "Subscriptions",
      "Personal care",
      "Fees"
    ).map(_ -> CategoryKind.Expense) ++
      List("Salary", "Business", "Investments", "Gifts received", "Refunds", "Other income").map(
        _ -> CategoryKind.Income
      )

  private[budget] val ImportedAtOnce = 100

  val layer: URLayer[
    BudgetAccountRepository & CatalogRepository & TransactionRepository & BudgetPlanRepository &
      ImportRepository,
    MoneyService
  ] = ZLayer.derive[MoneyService]

}
