package moneystack.service.accounting

import java.time.LocalDate
import java.util.UUID

import zio.*
import zio.test.*

import moneystack.model.accounting.*
import moneystack.model.text.{FreeText, Title}
import moneystack.service.accounting.BankingService.{NewBankRule, NewBankTransaction}
import moneystack.service.accounting.LedgerService.SystemAccounts
import moneystack.testkit.TestServices
import resourceserver.model.jose.Subject

/**
  * The bank feed over Postgres: import once, rules, categorising into the ledger and back.
  */
object BankingIntegrationSpec extends ZIOSpecDefault {

  private def date(month: Int, day: Int) = LocalDate.of(2026, month, day)
  private val bank                       = SystemAccounts.Bank
  private val farFuture                  = LocalDate.of(2030, 1, 1)
  private val accountant                 = Subject.assume(UUID.randomUUID().toString)

  private val books = ZIO.service[TestServices.AccountingServices]

  private def row(day: Int, description: Title, amount: Long, externalId: String) =
    NewBankTransaction(date(7, day), description, amount, Some(externalId))

  private def rule(
      name: Title,
      priority: Int,
      auto: Boolean,
      accountId: AccountId,
      ruleCondition: RuleCondition*
  ) =
    NewBankRule(
      name,
      Some(priority),
      RuleApplyTo.Both,
      Conjunction.All,
      ruleCondition.toList,
      accountId,
      None,
      auto
    )

  private def byExt(externalId: String) =
    books
      .flatMap(_.banking.transactions(Some(bank.id), None, 100))
      .map(_.find(_.externalId.contains(externalId)))
      .someOrFailException

  private val bankBalance =
    books
      .flatMap(_.ledger.trialBalance(farFuture))
      .map(
        _.rows
          .find(_.accountId == bank.id)
          .fold(0L)(r => (r.debitMinor.value: Long) - r.creditMinor.value)
      )

  private val aws = rule(
    Title("AWS"),
    10,
    auto = true,
    SystemAccounts.GeneralExpenses.id,
    RuleCondition(RuleField.Description, RuleOperator.Contains, "amazon web services")
  )

  private val stripe = rule(
    Title("Stripe payouts"),
    20,
    auto = false,
    SystemAccounts.Sales.id,
    RuleCondition(RuleField.Description, RuleOperator.StartsWith, "stripe"),
    RuleCondition(RuleField.Amount, RuleOperator.GreaterThan, "1000")
  )

  private val rows = List(
    row(1, Title("AMAZON WEB SERVICES EMEA"), -12_000, "tx-1"),
    row(2, Title("STRIPE PAYOUT 8812"), 50_000, "tx-2"),
    row(3, Title("Coffee"), -450, "tx-3")
  )

  def spec = suite("accounting banking, over Postgres")(
    test("refused: a rule without conditions, and one on an unknown account") {
      val unknown = AccountId.assume(UUID.randomUUID())
      for {
        accountingServices <- books
        empty              <-
          accountingServices.banking
            .createRule(rule(Title("empty"), 1, auto = false, SystemAccounts.GeneralExpenses.id))
            .flip
        refusedLedgerError <- accountingServices.banking
                                .createRule(
                                  rule(
                                    Title("bad"),
                                    1,
                                    auto = false,
                                    unknown,
                                    RuleCondition(RuleField.Description, RuleOperator.Contains, "x")
                                  )
                                )
                                .flip
      } yield assertTrue(
        empty match {
          case LedgerError.InvalidRule(_) => true
          case _                          => false
        },
        refusedLedgerError == LedgerError.UnknownAccount(unknown)
      )
    },
    test("import de-duplicates, auto-categorises matching rules and tags suggestions") {
      for {
        accountingServices <- books
        _                  <- accountingServices.banking.createRule(aws)
        _                  <- accountingServices.banking.createRule(stripe)
        firstImportResult  <-
          accountingServices.banking.importTransactions(bank.id, rows, accountant)
        secondImportResult <-
          accountingServices.banking.importTransactions(bank.id, rows.take(1), accountant)
        awsTx   <- byExt("tx-1")
        payout  <- byExt("tx-2")
        coffee  <- byExt("tx-3")
        balance <- bankBalance
      } yield assertTrue(
        (
          firstImportResult.imported,
          firstImportResult.duplicates,
          firstImportResult.matched,
          firstImportResult.categorized
        ) == (3, 0, 2, 1),
        (secondImportResult.imported, secondImportResult.duplicates) == (0, 1),
        awsTx.status == BankTransactionStatus.Categorized,
        awsTx.categoryAccountId.contains(SystemAccounts.GeneralExpenses.id),
        payout.status == BankTransactionStatus.Uncategorized,
        payout.ruleId.isDefined,
        coffee.ruleId.isEmpty,
        balance == -12_000L
      )
    },
    test("refused: the same rows imported by requests at the same moment are kept once") {
      for {
        accountingServices <- books
        results            <-
          ZIO.foreachPar(1 to 4)(_ =>
            accountingServices.banking.importTransactions(bank.id, rows, accountant)
          )
        feed <- accountingServices.banking.transactions(Some(bank.id), None, 100)
      } yield assertTrue(results.map(_.imported).sum == 3, feed.size == 3)
    },
    test("manual categorise, uncategorise, exclude and restore") {
      for {
        accountingServices <- books
        _                  <- accountingServices.banking.importTransactions(bank.id, rows, accountant)
        payout             <- byExt("tx-2")
        coffee             <- byExt("tx-3")
        categorized        <-
          accountingServices.banking
            .categorize(payout.id, SystemAccounts.Sales.id, None, accountant)
        twice <-
          accountingServices.banking
            .categorize(payout.id, SystemAccounts.Sales.id, None, accountant)
            .flip
        before                  <- bankBalance
        uncategorized           <- accountingServices.banking.uncategorize(payout.id, accountant)
        after                   <- bankBalance
        excludedBankTransaction <- accountingServices.banking.exclude(coffee.id)
        exclCat                 <-
          accountingServices.banking
            .categorize(coffee.id, SystemAccounts.GeneralExpenses.id, None, accountant)
            .flip
        restoredBankTransaction <- accountingServices.banking.restore(coffee.id)
        repeatedLedgerError     <- accountingServices.banking.restore(coffee.id).flip
      } yield assertTrue(
        categorized.status == BankTransactionStatus.Categorized,
        twice == LedgerError.InvalidTransactionState("categorized", "categorize"),
        before == 50_000L,
        uncategorized.status == BankTransactionStatus.Uncategorized,
        uncategorized.entryId.isEmpty,
        after == 0L,
        excludedBankTransaction.status == BankTransactionStatus.Excluded,
        exclCat == LedgerError.InvalidTransactionState("excluded", "categorize"),
        restoredBankTransaction.status == BankTransactionStatus.Uncategorized,
        repeatedLedgerError == LedgerError.InvalidTransactionState("uncategorized", "restore")
      )
    },
    test("running rules again picks up newly created rules") {
      for {
        accountingServices <- books
        _                  <- accountingServices.banking.importTransactions(bank.id, rows, accountant)
        _                  <- accountingServices.banking.createRule(
               rule(
                 Title("Coffee"),
                 5,
                 auto = true,
                 SystemAccounts.GeneralExpenses.id,
                 RuleCondition(RuleField.Description, RuleOperator.Equals, "coffee")
               )
             )
        ran    <- accountingServices.banking.runRules(accountant)
        coffee <- byExt("tx-3")
      } yield assertTrue(ran.categorized == 1, coffee.status == BankTransactionStatus.Categorized)
    },
    test("refused: a bank feed into an account that doesn't hold money") {
      books
        .flatMap(_.banking.importTransactions(SystemAccounts.Sales.id, rows, accountant).flip)
        .map {
          case LedgerError.WrongAccountType(_, _) => assertCompletes
          case other                              => assertNever(other.toString)
        }
    },
    test("a categorisation in a locked period is reported, not lost") {
      for {
        accountingServices <- books
        now                <- Clock.instant
        _                  <- accountingServices.banking.createRule(
               rule(
                 Title("Coffee"),
                 5,
                 auto = true,
                 SystemAccounts.GeneralExpenses.id,
                 RuleCondition(RuleField.Description, RuleOperator.Equals, "coffee")
               )
             )
        _ <- accountingServices.ledger.setLock(
               LedgerLock(date(7, 31), None, None, FreeText("July close"), accountant, now)
             )
        csvImportResult <- accountingServices.banking.importTransactions(
                             bank.id,
                             List(row(20, Title("COFFEE"), -300, "tx-20")),
                             accountant
                           )
        bankTransaction <- byExt("tx-20")
      } yield assertTrue(
        (csvImportResult.matched, csvImportResult.categorized, csvImportResult.failed.size) == (
          1,
          0,
          1
        ),
        csvImportResult.failed.head._2.contains("PeriodLocked"),
        bankTransaction.status == BankTransactionStatus.Uncategorized
      )
    }
  ).provideLayer(TestServices.accounting) @@ TestAspect.timeout(3.minutes)

}
