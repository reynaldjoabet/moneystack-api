package moneystack.service.budget

import java.time.{Instant, LocalDate}

import zio.*

import moneystack.http.request.budget.{CreateRuleRequest, SaveTransactionRequest}
import moneystack.http.response.budget.{RuleRun, TransactionImportReport}
import moneystack.model.budget.*
import moneystack.model.error.BudgetError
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
  * Budget automation rules, bank/file statement imports, and CSV export.
  */
private[budget] final class BudgetRuleImportService(
    budgetAccountRepository: BudgetAccountRepository,
    catalog: CatalogRepository,
    transactionRepository: TransactionRepository,
    plans: BudgetPlanRepository,
    importRepository: ImportRepository,
    accounts: BudgetAccountCatalogService,
    ownedBy: (Subject, Option[SaveTransactionRequest]) => UIO[OwnedEntities]
) {

  import MoneyService.*

  // ---- rules ----

  def rules(owner: Subject): UIO[List[Rule]] = plans.rules(owner)

  def createRule(owner: Subject, createRuleRequest: CreateRuleRequest): IO[BudgetError, Rule] =
    for {
      _          <- ZIO.fromEither(Rules.validate(createRuleRequest.conditions, createRuleRequest.actions))
      categories <- catalog.categories(owner)
      payees     <- catalog.payees(owner)
      tags       <- catalog.tags(owner)
      _          <- ZIO.foreachDiscard(createRuleRequest.actions) {
             case Action.SetCategory(c) =>
               found(categories.find(_.id == c), BudgetError.CategoryNotFound(c)).flatMap(x =>
                 ZIO.fromEither(TransactionDrafts.usable(x))
               )
             case Action.SetPayee(p) =>
               check(payees.exists(_.id == p), BudgetError.PayeeNotFound(p))
             case Action.AddTags(tagIds) =>
               ZIO.foreachDiscard(tagIds)(t =>
                 check(tags.exists(_.id == t), BudgetError.TagNotFound(t))
               )
             case Action.SetNote(_, _) | Action.ExcludeFromStats => ZIO.unit
           }
      rules <- plans.rules(owner)
      id    <- newId
      now   <- Clock.instant
      rule  <- plans.createRule(
                Rule(
                  RuleId.assume(id),
                  owner,
                  createRuleRequest.name,
                  createRuleRequest.position.getOrElse(
                    rules.map(_.position).maxOption.fold(1)(_ + 1)
                  ),
                  enabled = true,
                  createRuleRequest.matchAll.getOrElse(true),
                  createRuleRequest.conditions,
                  createRuleRequest.actions,
                  0L,
                  now
                )
              )
    } yield rule

  def deleteRule(owner: Subject, ruleId: RuleId): IO[BudgetError, Unit] =
    plans
      .deleteRule(owner, ruleId)
      .flatMap(deleted => check(deleted, BudgetError.RuleNotFound(ruleId)))

  def runRuleOnHistory(owner: Subject, ruleId: RuleId, apply: Boolean): IO[BudgetError, RuleRun] =
    for {
      categories <- catalog.categories(owner)
      rule       <-
        plans
          .rules(owner)
          .flatMap(rules =>
            found(
              Rules.usable(rules, categories).find(_.id == ruleId),
              BudgetError.RuleNotFound(ruleId)
            )
          )
      budgetAccounts     <- budgetAccountRepository.owned(owner)
      transactions       <- transactionRepository.forBudgetAccounts(owner, budgetAccounts.map(_.id))
      holds               = Rules.matcher(rule)
      matched             = transactions.filter(t => t.ownerId == owner && holds(t))
      changedTransactions = matched.map(Rules.applyTo(rule, _)).zip(matched).collect {
                              case (after, before) if after != before => after
                            }
      _ <- (transactionRepository.replaceAll(owner, changedTransactions) *> plans.recordMatches(
             owner,
             Map(rule.id -> changedTransactions.size.toLong)
           ))
             .when(apply)
    } yield RuleRun(matched.size, changedTransactions.size, apply, changedTransactions)

  // ---- files ----

  def importStatement(
      owner: Subject,
      budgetAccountId: BudgetAccountId,
      statement: String,
      dryRun: Boolean,
      statementFormat: StatementFormat = StatementFormat.Csv,
      dateOrder: Option[DateOrder] = None
  ): IO[BudgetError, TransactionImportReport] =
    for {
      targetBudgetAccount <- accounts.ownedBudgetAccount(owner, budgetAccountId)
      parsedStatement      = statementFormat match {
                          case StatementFormat.Csv => BudgetCsv.parse(statement)
                          case StatementFormat.Ofx =>
                            OfxStatement.parse(statement, targetBudgetAccount.currency)
                          case StatementFormat.Qif => QifStatement.parse(statement, dateOrder)
                        }
      _                  <- check(parsedStatement.errors.isEmpty, BudgetError.ImportFailed(parsedStatement.errors))
      freshStatementRows <- notImported(targetBudgetAccount, parsedStatement.rows)
      categories         <- catalog.categories(owner)
      wanted              =
        freshStatementRows
          .flatMap(r =>
            r.category.map(
              _ -> (if (r.kind == TransactionKind.Income) CategoryKind.Income
                    else CategoryKind.Expense)
            )
          )
          .distinct
      missing = wanted.filterNot { case (n, k) =>
                  categories.exists(c => c.name.equalsIgnoreCase(n) && c.kind == k)
                }
      _ <- accounts
             .newCategories(owner, missing)
             .flatMap(catalog.ensureCategories(owner, _))
             .unless(dryRun)
      now                  <- Clock.instant
      transactions         <- importedTransactions(owner, targetBudgetAccount, freshStatementRows, now)
      recordedImportRecord <-
        if (dryRun) ZIO.none
        else
          newId.flatMap(id =>
            importRepository.record(
              ImportId.assume(id),
              owner,
              targetBudgetAccount.id,
              parsedStatement.rows.size,
              transactions,
              now
            )
          )
      inserted = if (dryRun) transactions.size else recordedImportRecord.fold(0)(_.imported)
    } yield TransactionImportReport(
      parsedStatement.rows.size,
      inserted,
      parsedStatement.rows.size - inserted,
      missing.map((categoryName, _) => categoryName),
      Nil,
      recordedImportRecord.map(_.id)
    )

  def bankTransactions(
      owner: Subject,
      budgetAccountId: BudgetAccountId,
      statementRows: List[StatementRow]
  ): IO[BudgetError, List[Transaction]] =
    for {
      targetBudgetAccount <- accounts.ownedBudgetAccount(owner, budgetAccountId)
      freshStatementRows  <- notImported(targetBudgetAccount, statementRows)
      now                 <- Clock.instant
      transactions        <- importedTransactions(owner, targetBudgetAccount, freshStatementRows, now)
    } yield transactions

  private def notImported(
      budgetAccount: BudgetAccount,
      statementRows: List[StatementRow]
  ): UIO[List[StatementRow]] =
    for {
      known         <- transactionRepository.importKeys(budgetAccount.ownerId, budgetAccount.id)
      keyAccountIds <-
        budgetAccountRepository
          .mergedInto(budgetAccount.ownerId, budgetAccount.id)
          .map(budgetAccount.id :: _)
    } yield statementRows
      .distinctBy(_.key(budgetAccount.id))
      .filterNot(r => keyAccountIds.exists(id => known(r.key(id))))

  private def importedTransactions(
      owner: Subject,
      budgetAccount: BudgetAccount,
      statementRows: List[StatementRow],
      now: Instant
  ): UIO[List[Transaction]] =
    for {
      ownedEntities <- ownedBy(owner, None)
      ids           <- ZIO.foreach(statementRows)(r => newId.map(TransactionId.assume(_) -> r))
      transactions  <-
        ZIO.foreach(ids.grouped(ImportedAtOnce).toList)(part =>
          ZIO.succeed(TransactionDrafts.imported(owner, budgetAccount, part, ownedEntities, now))
        )
    } yield transactions.flatten

  def exportCsv(user: Subject, from: LocalDate, to: LocalDate): IO[BudgetError, String] =
    for {
      budgetAccounts <- accounts.accessibleBudgetAccounts(user)
      owners          = budgetAccounts.map(_.ownerId).distinct
      transactions   <-
        transactionRepository
          .betweenIfWithinLimit(user, budgetAccounts.map(_.id), from, to, MaxExport)
          .someOrFail(
            BudgetError.Invalid("too many transactions for one file, ask for a shorter period")
          )
      categories <-
        catalog.categoriesAmong(user, owners, transactions.flatMap(_.categoryId).distinct)
      payees <- catalog.payeesAmong(user, owners, transactions.flatMap(_.payeeId).distinct)
      tags   <- catalog.tagsAmong(user, owners, transactions.flatMap(_.allTags).distinct)
    } yield BudgetCsv.write(
      transactions.map(_.seenBy(user, budgetAccounts.map(_.id).toSet)),
      budgetAccounts.map(a => a.id -> a).toMap,
      categories.map(c => c.id -> c).toMap,
      payees.map(p => p.id -> p).toMap,
      tags.map(t => t.id -> t).toMap
    )

}
