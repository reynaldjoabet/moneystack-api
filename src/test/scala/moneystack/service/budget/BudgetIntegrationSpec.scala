package moneystack.service.budget

import java.time.LocalDate
import java.util.UUID

import zio.*
import zio.test.*

import moneystack.http.request.budget.{
  CreateBudgetAccountRequest,
  CreateRecurringTransactionRequest,
  Filter,
  SaveTransactionRequest
}
import moneystack.model.{Frequency, Period, Title}
import moneystack.model.budget.*
import moneystack.model.error.BudgetError
import moneystack.model.money.CurrencyCode
import moneystack.testkit.{BudgetServices, JavaTimeEquality, TestServices}
import resourceserver.model.jose.Subject

/**
  * The budget module over Postgres: who may see and change what, and the writes that must happen
  * once.
  */
object BudgetIntegrationSpec extends ZIOSpecDefault with JavaTimeEquality {

  private val usd                        = CurrencyCode.USD
  private def date(month: Int, day: Int) = LocalDate.of(2026, month, day)
  private def newUser                    = Subject.assume(UUID.randomUUID().toString)

  private val module = ZIO.service[BudgetServices]

  private def budgetAccount(owner: Subject, name: Title, opening: Long = 0L) =
    module.flatMap(
      _.money.createBudgetAccount(
        owner,
        CreateBudgetAccountRequest(name, BudgetAccountKind.Checking, usd, Some(opening))
      )
    )

  private def expense(budgetAccount: BudgetAccount, amount: Long, date: LocalDate, title: Title) =
    SaveTransactionRequest(
      budgetAccount.id,
      TransactionKind.Expense,
      amount,
      date,
      title,
      None,
      None,
      None,
      None,
      None,
      None,
      None,
      None,
      None,
      None
    )

  private def all = Filter(None, None, None, date(1, 1), date(12, 31), 100)

  private def income(budgetAccount: BudgetAccount, amount: Long, date: LocalDate, title: Title) =
    expense(budgetAccount, amount, date, title).copy(kind = TransactionKind.Income)

  private def csv(rows: String*) = ("date,description,amount" +: rows).mkString("", "\n", "\n")

  private def category(owner: Subject, name: String) =
    module.flatMap(_.money.categories(owner)).map(_.find(_.name == name).get)

  def spec = suite("budget, over Postgres")(
    test("a new account comes with the default categories") {
      val testUser = newUser
      for {
        _              <- budgetAccount(testUser, Title("Main"))
        budgetServices <- module
        categories     <- budgetServices.money.categories(testUser)
      } yield assertTrue(categories.nonEmpty, categories.forall(_.ownerId == testUser))
    },
    test("a refund is suggested the purchases it can be for, the same amount first") {
      val (testUser, other) = (newUser, newUser)
      for {
        budgetServices <- module
        mine           <- budgetAccount(testUser, Title("Main"))
        theirs         <- budgetAccount(other, Title("Theirs"))
        euros          <-
          budgetServices.money.createBudgetAccount(
            testUser,
            CreateBudgetAccountRequest(
              Title("Euros"),
              BudgetAccountKind.Checking,
              CurrencyCode.EUR,
              None
            )
          )
        add = (owner: Subject, saveTransactionRequest: SaveTransactionRequest) =>
                budgetServices.money.addTransaction(owner, saveTransactionRequest)
        near <- add(testUser, expense(mine, 9_000, date(6, 9), Title("near")))
        same <- add(testUser, expense(mine, 5_000, date(3, 1), Title("same amount")))
        far  <- add(testUser, expense(mine, 9_000, date(5, 1), Title("far")))
        _    <- add(testUser, expense(mine, 4_999, date(6, 9), Title("too small")))
        _    <- add(testUser, expense(mine, 5_000, date(6, 11), Title("after it")))
        _    <- add(
               testUser,
               expense(mine, 5_000, date(1, 1), Title("too long ago")).copy(date =
                 LocalDate.of(2025, 12, 9)
               )
             )
        _        <- add(testUser, expense(euros, 5_000, date(6, 9), Title("other currency")))
        _        <- add(testUser, income(mine, 5_000, date(6, 9), Title("also income")))
        _        <- add(other, expense(theirs, 5_000, date(6, 9), Title("somebody else's")))
        returned <- add(testUser, expense(mine, 5_000, date(6, 9), Title("refunded")))
        refund   <-
          add(
            testUser,
            income(mine, 5_000, date(6, 9), Title("a refund")).copy(refundOf = Some(returned.id))
          )
        money       <- add(testUser, income(mine, 5_000, date(6, 10), Title("money back")))
        found       <- budgetServices.money.refundSuggestions(testUser, money.id, 10)
        first       <- budgetServices.money.refundSuggestions(testUser, money.id, 1)
        backwards   <- budgetServices.money.refundSuggestions(testUser, near.id, 10)
        linked      <- budgetServices.money.refundSuggestions(testUser, refund.id, 10)
        paidBack    <- budgetServices.money.refundSuggestions(testUser, returned.id, 10)
        budgetError <- budgetServices.money.refundSuggestions(other, money.id, 10).flip
      } yield assertTrue(
        found.map(_.id) == List(same.id, near.id, far.id),
        first.map(_.id) == List(same.id),
        backwards.map(_.title: String).toSet == Set("also income", "money back"),
        linked.isEmpty,
        paidBack.isEmpty,
        budgetError == BudgetError.TransactionNotFound(money.id)
      )
    },
    test("refused: writing to an account shared read-only") {
      val (alice, bob) = (newUser, newUser)
      for {
        budgetServices         <- module
        joint                  <- budgetAccount(alice, Title("Joint"))
        _                      <- budgetServices.money.shareBudgetAccount(alice, joint.id, bob)
        _                      <- budgetServices.money.acceptInvitation(bob, joint.id)
        seenBudgetAccountViews <- budgetServices.money.budgetAccounts(bob)
        budgetError            <-
          budgetServices.money
            .addTransaction(bob, expense(joint, 100, date(1, 2), Title("sneaky")))
            .flip
      } yield assertTrue(
        seenBudgetAccountViews.exists(v => v.budgetAccount.id == joint.id && v.shared),
        budgetError == BudgetError.BudgetAccountNotFound(joint.id)
      )
    },
    test("refused: another user's transaction can't be changed or deleted") {
      val (alice, bob) = (newUser, newUser)
      for {
        budgetServices    <- module
        mainBudgetAccount <- budgetAccount(alice, Title("Main"))
        transaction       <-
          budgetServices.money
            .addTransaction(alice, expense(mainBudgetAccount, 500, date(2, 1), Title("Lunch")))
        refusedBudgetError <-
          budgetServices.money
            .updateTransaction(
              bob,
              transaction.id,
              expense(mainBudgetAccount, 1, date(2, 1), Title("Lunch"))
            )
            .flip
        deletedBudgetError <- budgetServices.money.deleteTransaction(bob, transaction.id).flip
      } yield assertTrue(
        refusedBudgetError == BudgetError.TransactionNotFound(transaction.id),
        deletedBudgetError == BudgetError.TransactionNotFound(transaction.id)
      )
    },
    test("balances follow transactions and transfers") {
      val testUser = newUser
      for {
        budgetServices <- module
        checking       <- budgetAccount(testUser, Title("Checking"), opening = 100_000)
        savings        <- budgetAccount(testUser, Title("Savings"))
        _              <- budgetServices.money.addTransaction(
               testUser,
               expense(checking, 2_500, date(3, 1), Title("Groceries"))
             )
        _ <-
          budgetServices.money.addTransaction(
            testUser,
            expense(checking, 10_000, date(3, 2), Title("To savings"))
              .copy(kind = TransactionKind.Transfer, toBudgetAccountId = Some(savings.id))
          )
        balance <- budgetServices.insights.balances(testUser, date(3, 31), usd)
      } yield assertTrue(
        balance.budgetAccounts
          .find(_.budgetAccountId == checking.id)
          .map(_.balanceMinor)
          .contains(87_500L),
        balance.budgetAccounts
          .find(_.budgetAccountId == savings.id)
          .map(_.balanceMinor)
          .contains(10_000L),
        balance.netWorthMinor == 97_500L
      )
    },
    test("a deleted transaction can be restored once") {
      val testUser = newUser
      for {
        budgetServices    <- module
        mainBudgetAccount <- budgetAccount(testUser, Title("Main"))
        transaction       <-
          budgetServices.money
            .addTransaction(testUser, expense(mainBudgetAccount, 700, date(4, 1), Title("Book")))
        _                   <- budgetServices.money.deleteTransaction(testUser, transaction.id)
        trash               <- budgetServices.money.trash(testUser)
        back                <- budgetServices.money.restoreTransaction(testUser, transaction.id)
        repeatedBudgetError <-
          budgetServices.money.restoreTransaction(testUser, transaction.id).flip
        listedTransactions <-
          budgetServices.money.transactions(
            testUser,
            Filter(None, None, None, date(1, 1), date(12, 31), 100)
          )
      } yield assertTrue(
        trash.map(_.transaction.id) == List(transaction.id),
        back.id == transaction.id,
        repeatedBudgetError == BudgetError.TransactionNotFound(transaction.id),
        listedTransactions.map(_.id) == List(transaction.id)
      )
    },
    test(
      "refused: recording one recurring transaction occurrence twice, from many requests at once"
    ) {
      val testUser = newUser
      for {
        budgetServices       <- module
        mainBudgetAccount    <- budgetAccount(testUser, Title("Main"))
        recurringTransaction <- budgetServices.plans.createRecurringTransaction(
                                  testUser,
                                  CreateRecurringTransactionRequest(
                                    RecurringTransactionKind.Bill,
                                    Title("Rent"),
                                    mainBudgetAccount.id,
                                    TransactionKind.Expense,
                                    120_000,
                                    None,
                                    None,
                                    None,
                                    Frequency.Monthly,
                                    None,
                                    date(1, 1),
                                    None,
                                    None,
                                    None,
                                    None
                                  )
                                )
        results <-
          ZIO.foreachPar(1 to 8)(_ =>
            budgetServices.plans.pay(testUser, recurringTransaction.id, None, None).either
          )
        transactions <-
          budgetServices.money.transactions(
            testUser,
            Filter(None, None, None, date(1, 1), date(12, 31), 100)
          )
        paid = transactions
                 .filter(_.recurringTransactionId.contains(recurringTransaction.id))
                 .flatMap(_.dueDate)
        // A request that reads the recurring transaction after another one paid pays the next month, as it should; what must
        // not happen is one month recorded twice, or a success that recorded nothing.
      } yield assertTrue(
        paid.nonEmpty,
        paid.distinct == paid,
        results.count(_.isRight) == paid.size,
        results.collect { case Left(e) => e }.forall {
          case BudgetError.AlreadyRecorded(id, _) => id == recurringTransaction.id
          case _                                  => false
        }
      )
    },
    test("a CSV import skips rows already imported and can be undone") {
      val testUser = newUser
      val csv      = "date,description,amount\n2026-08-01,Coffee,-3.50\n2026-08-02,Tea,-2.00\n"
      for {
        budgetServices         <- module
        mainBudgetAccount      <- budgetAccount(testUser, Title("Main"))
        firstTransactionReport <-
          budgetServices.money.importStatement(testUser, mainBudgetAccount.id, csv, dryRun = false)
        secondTransactionReport <-
          budgetServices.money.importStatement(testUser, mainBudgetAccount.id, csv, dryRun = false)
        undone                <- budgetServices.money.undoImport(testUser, firstTransactionReport.importId.get)
        remainingTransactions <-
          budgetServices.money.transactions(
            testUser,
            Filter(None, None, None, date(1, 1), date(12, 31), 100)
          )
      } yield assertTrue(
        firstTransactionReport.imported == 2,
        secondTransactionReport.imported == 0,
        secondTransactionReport.duplicates == 2,
        undone == 2,
        remainingTransactions.isEmpty
      )
    },
    test("refused: undoing another user's import") {
      val (alice, bob) = (newUser, newUser)
      for {
        budgetServices    <- module
        mainBudgetAccount <- budgetAccount(alice, Title("Main"))
        csvImportReport   <- budgetServices.money.importStatement(
                             alice,
                             mainBudgetAccount.id,
                             "date,description,amount\n2026-08-01,Coffee,-3.50\n",
                             dryRun = false
                           )
        budgetError <- budgetServices.money.undoImport(bob, csvImportReport.importId.get).flip
      } yield assertTrue(budgetError == BudgetError.ImportNotFound(csvImportReport.importId.get))
    },
    test(
      "imports wait for review, and two sides linked by many requests at once become one transfer"
    ) {
      val (testUser, other) = (newUser, newUser)
      val outCsv            = csv("2026-03-01,To savings,-50.00", "2026-03-02,Coffee,-3.50")
      val inCsv             = csv("2026-03-02,From checking,50.00")
      for {
        budgetServices       <- module
        checking             <- budgetAccount(testUser, Title("Checking"), opening = 10_000)
        savings              <- budgetAccount(testUser, Title("Savings"))
        _                    <- budgetServices.money.importStatement(testUser, checking.id, outCsv, dryRun = false)
        _                    <- budgetServices.money.importStatement(testUser, savings.id, inCsv, dryRun = false)
        review               <- budgetServices.money.review(testUser, 10)
        hidden               <- budgetServices.money.review(other, 10)
        foundTransferMatches <-
          budgetServices.money
            .transferSuggestions(testUser, Period(date(1, 1), date(12, 31)), 0, 10)
        pair =
          TransferPair(foundTransferMatches.head.expense.id, foundTransferMatches.head.income.id)
        theirLinkedTransfers <- budgetServices.money.linkTransfers(other, List(pair))
        linkedTransfers      <-
          ZIO.foreachPar(1 to 8)(_ => budgetServices.money.linkTransfers(testUser, List(pair)))
        repeatedImportReport <-
          budgetServices.money.importStatement(testUser, checking.id, outCsv, dryRun = false)
        again2           <- budgetServices.money.importStatement(testUser, savings.id, inCsv, dryRun = false)
        transactions     <- budgetServices.money.transactions(testUser, all)
        balance          <- budgetServices.insights.balances(testUser, date(12, 31), usd)
        coffeeTransaction = transactions.find(_.title == "Coffee").get
        stolen           <- budgetServices.money.markReviewed(other, List(coffeeTransaction.id)).either
        done             <- budgetServices.money.markReviewed(testUser, List(coffeeTransaction.id))
        twice            <- budgetServices.money.markReviewed(testUser, List(coffeeTransaction.id))
        remainingReview  <- budgetServices.money.review(testUser, 10)
      } yield assertTrue(
        (review.waiting, review.items.count(_.transfer.isDefined)) == (3, 2),
        (hidden.waiting, hidden.items.size) == (0, 0),
        foundTransferMatches.size == 1,
        theirLinkedTransfers.linked == 0,
        linkedTransfers.map(_.linked).sum == 1,
        (repeatedImportReport.imported, again2.imported) == (0, 0),
        transactions.size == 2,
        balance.budgetAccounts.map(a => a.budgetAccountId -> a.balanceMinor).toMap == Map(
          checking.id -> 4_650L,
          savings.id  -> 5_000L
        ),
        stolen.forall(_ == 0),
        (done, twice, remainingReview.waiting) == (1, 0, 0)
      )
    },
    test("a rejected pair isn't suggested until it is restored, and only its owner can say so") {
      val (testUser, other) = (newUser, newUser)
      val yearPeriod        = Period(date(1, 1), date(12, 31))
      for {
        budgetServices     <- module
        checking           <- budgetAccount(testUser, Title("Checking"))
        savings            <- budgetAccount(testUser, Title("Savings"))
        expenseTransaction <-
          budgetServices.money
            .addTransaction(testUser, expense(checking, 900, date(3, 1), Title("Out")))
        incomeTransaction <-
          budgetServices.money
            .addTransaction(testUser, income(savings, 900, date(3, 1), Title("In")))
        pair                     = TransferPair(expenseTransaction.id, incomeTransaction.id)
        foreign                 <- budgetServices.money.rejectTransfers(other, List(pair))
        first                   <- budgetServices.money.rejectTransfers(testUser, List(pair))
        second                  <- budgetServices.money.rejectTransfers(testUser, List(pair))
        noTransferMatches       <- budgetServices.money.transferSuggestions(testUser, yearPeriod, 0, 10)
        listedRejectedTransfers <- budgetServices.money.rejectedTransfers(testUser)
        restored                <- budgetServices.money.restoreRejected(other, pair).either
        _                       <- budgetServices.money.restoreRejected(testUser, pair)
        one                     <- budgetServices.money.transferSuggestions(testUser, yearPeriod, 0, 10)
      } yield assertTrue(
        (foreign, first, second) == (0, 1, 0),
        noTransferMatches.isEmpty,
        listedRejectedTransfers.map(r => (r.expense.id, r.income.id)) == List(
          (expenseTransaction.id, incomeTransaction.id)
        ),
        restored.isLeft,
        one.map(x => (x.expense.id, x.income.id)) == List(
          (expenseTransaction.id, incomeTransaction.id)
        )
      )
    },
    test("bulk conversion to transfers counts first, says what it skipped, and the import can still be undone") {
      val (testUser, other) = (newUser, newUser)
      val statement         = csv("2026-03-02,From checking,50.00")
      for {
        budgetServices     <- module
        checking           <- budgetAccount(testUser, Title("Checking"), opening = 10_000)
        savings            <- budgetAccount(testUser, Title("Savings"))
        theirBudgetAccount <- budgetAccount(other, Title("Theirs"))
        importReport       <-
          budgetServices.money.importStatement(testUser, savings.id, statement, dryRun = false)
        incomeTransaction <- budgetServices.money.transactions(testUser, all).map(_.head)
        existingTransfer  <-
          budgetServices.money.addTransaction(
            testUser,
            expense(checking, 100, date(3, 3), Title("T"))
              .copy(kind = TransactionKind.Transfer, toBudgetAccountId = Some(savings.id))
          )
        transactionIds      = List(incomeTransaction.id, existingTransfer.id)
        refusedBudgetError <-
          budgetServices.money
            .convertToTransfers(testUser, transactionIds, theirBudgetAccount.id, dryRun = false)
            .flip
        previewBulkTransfer <-
          budgetServices.money
            .convertToTransfers(testUser, transactionIds, checking.id, dryRun = true)
        unchangedTransaction <-
          budgetServices.money
            .transactions(testUser, all)
            .map(_.find(_.id == incomeTransaction.id).get)
        finishedBulkTransfer <-
          budgetServices.money
            .convertToTransfers(testUser, transactionIds, checking.id, dryRun = false)
        afterTransaction <-
          budgetServices.money
            .transactions(testUser, all)
            .map(_.find(_.id == incomeTransaction.id).get)
        repeatedImportReport <-
          budgetServices.money.importStatement(testUser, savings.id, statement, dryRun = false)
        undone <- budgetServices.money.undoImport(testUser, importReport.importId.get)
      } yield assertTrue(
        refusedBudgetError == BudgetError.BudgetAccountNotFound(theirBudgetAccount.id),
        (
          previewBulkTransfer.converted,
          previewBulkTransfer.skipped,
          previewBulkTransfer.applied
        ) == (
          1,
          Map("already_transfer" -> 1),
          false
        ),
        unchangedTransaction.kind == TransactionKind.Income,
        (finishedBulkTransfer.converted, finishedBulkTransfer.applied) == (1, true),
        (
          afterTransaction.kind,
          afterTransaction.budgetAccountId,
          afterTransaction.toBudgetAccountId
        ) == (
          TransactionKind.Transfer,
          checking.id,
          Some(savings.id)
        ),
        repeatedImportReport.imported == 0,
        undone == 1
      )
    },
    test("default tags, split tags and split refunds are stored; tags filter transactions") {
      val (testUser, other) = (newUser, newUser)
      for {
        budgetServices    <- module
        mainBudgetAccount <- budgetAccount(testUser, Title("Main"))
        food              <- category(testUser, "Groceries")
        salaryCategory    <- category(testUser, "Salary")
        work              <- budgetServices.money.createTag(testUser, Title("work"))
        trip              <- budgetServices.money.createTag(testUser, Title("trip"))
        theirTag          <- budgetServices.money.createTag(other, Title("theirs"))
        beforeTransaction <-
          budgetServices.money.addTransaction(
            testUser,
            expense(mainBudgetAccount, 1_000, date(2, 1), Title("Before"))
              .copy(categoryId = Some(food.id))
          )
        foreign <-
          budgetServices.money
            .setDefaultTags(testUser, food.id, List(theirTag.id), apply = false)
            .flip
        notMine             <- budgetServices.money.setDefaultTags(other, food.id, Nil, apply = true).flip
        set                 <- budgetServices.money.setDefaultTags(testUser, food.id, List(work.id), apply = true)
        repeatedDefaultTags <-
          budgetServices.money.setDefaultTags(testUser, food.id, List(work.id), apply = true)
        afterTransaction <-
          budgetServices.money.addTransaction(
            testUser,
            expense(mainBudgetAccount, 2_000, date(2, 2), Title("After"))
              .copy(categoryId = Some(food.id))
          )
        splits = List(
                   Split(food.id, 300, None, List(trip.id), Some(beforeTransaction.id)),
                   Split(salaryCategory.id, 200, None, Nil, None)
                 )
        refund <-
          budgetServices.money.addTransaction(
            testUser,
            income(mainBudgetAccount, 500, date(2, 3), Title("Refund")).copy(splits = Some(splits))
          )
        taggedTransactions <-
          budgetServices.money.transactions(testUser, all.copy(tags = List(trip.id)))
        restTransactions <-
          budgetServices.money.transactions(testUser, all.copy(excludedTags = List(trip.id)))
        _    <- budgetServices.money.deleteTransaction(testUser, refund.id)
        back <- budgetServices.money.restoreTransaction(testUser, refund.id)
      } yield assertTrue(
        foreign == BudgetError.TagNotFound(theirTag.id),
        notMine == BudgetError.CategoryNotFound(food.id),
        (set.updated, repeatedDefaultTags.updated) == (1, 0),
        afterTransaction.tags == List(work.id),
        taggedTransactions.map(x => (x.id, x.splits)) == List((refund.id, splits)),
        restTransactions.map(x => (x.id, x.tags)).toSet == Set(
          (beforeTransaction.id, List(work.id)),
          (afterTransaction.id, List(work.id))
        ),
        back.splits == splits
      )
    },
    test("refused: a new transaction in an archived category") {
      val testUser = newUser
      for {
        budgetServices    <- module
        mainBudgetAccount <- budgetAccount(testUser, Title("Main"))
        food              <- category(testUser, "Groceries")
        _                 <- budgetServices.money.setCategoryArchived(testUser, food.id, archived = true)
        budgetError       <-
          budgetServices.money
            .addTransaction(
              testUser,
              expense(mainBudgetAccount, 1, date(2, 1), Title("After"))
                .copy(categoryId = Some(food.id))
            )
            .flip
      } yield assertTrue(budgetError == BudgetError.Invalid("category Groceries is archived"))
    },
    test("a moved payment is paid once on its new day, the next one keeps its own, and the calendar shows it") {
      val (testUser, other) = (newUser, newUser)
      for {
        budgetServices       <- module
        mainBudgetAccount    <- budgetAccount(testUser, Title("Main"), opening = 10_000)
        recurringTransaction <- budgetServices.plans.createRecurringTransaction(
                                  testUser,
                                  CreateRecurringTransactionRequest(
                                    RecurringTransactionKind.Bill,
                                    Title("Rent"),
                                    mainBudgetAccount.id,
                                    TransactionKind.Expense,
                                    6_000,
                                    None,
                                    None,
                                    None,
                                    Frequency.Monthly,
                                    None,
                                    date(1, 31),
                                    None,
                                    None,
                                    Some(true),
                                    None,
                                    Some(true)
                                  )
                                )
        notMine <-
          budgetServices.plans.moveNext(other, recurringTransaction.id, Some(date(1, 28))).flip
        tooFar <-
          budgetServices.plans.moveNext(testUser, recurringTransaction.id, Some(date(2, 28))).either
        _   <- budgetServices.plans.moveNext(testUser, recurringTransaction.id, Some(date(1, 28)))
        cal <-
          budgetServices.plans.calendar(testUser, Period(date(1, 1), date(2, 28)), date(1, 5), usd)
        runs                               <- ZIO.foreachPar(1 to 4)(_ => budgetServices.plans.processDue(testUser, date(1, 28)))
        transactions                       <- budgetServices.money.transactions(testUser, all)
        remainingRecurringTransactionViews <- budgetServices.plans.recurringTransactions(testUser)
        waiting                            <- budgetServices.money.review(testUser, 10)
      } yield assertTrue(
        notMine == BudgetError.RecurringTransactionNotFound(recurringTransaction.id),
        tooFar.isLeft,
        cal.lowBalances.map(l => (l.date, l.balanceMinor)) == List((date(2, 28), -2_000L)),
        runs.sum == 1,
        transactions.map(x => (x.date, x.dueDate)) == List((date(1, 28), Some(date(1, 31)))),
        remainingRecurringTransactionViews.map(v =>
          (v.nextDue, v.recurringTransaction.movedTo)
        ) == List(
          (Some(date(2, 28)), None)
        ),
        waiting.waiting == 1
      )
    },
    test("due payments are recorded once each, 100 at most, also while the user pays by hand") {
      val testUser                                                     = newUser
      def daily(title: String, budgetAccount: BudgetAccount, day: Int) =
        CreateRecurringTransactionRequest(
          RecurringTransactionKind.Bill,
          Title.assume(title),
          budgetAccount.id,
          TransactionKind.Expense,
          1,
          None,
          None,
          None,
          Frequency.Daily,
          None,
          date(1, day),
          None,
          None,
          Some(true),
          None,
          None
        )
      val until = date(3, 11) // 70 days
      for {
        budgetServices    <- module
        plans              = budgetServices.plans
        mainBudgetAccount <- budgetAccount(testUser, Title("Main"))
        first             <- plans.createRecurringTransaction(testUser, daily("A", mainBudgetAccount, 1))
        second            <- plans.createRecurringTransaction(testUser, daily("B", mainBudgetAccount, 1))
        stopped           <- plans.createRecurringTransaction(testUser, daily("C", mainBudgetAccount, 1))
        _                 <- plans.setRecurringTransactionActive(testUser, stopped.id, active = false)
        one               <- plans.processDue(testUser, until)
        // Together with payments by hand. An error is fine for these, a deadlock would be a defect
        (runs, paid) <-
          ZIO.foreachPar(1 to 8)(_ => plans.processDue(testUser, until)) <&>
            ZIO.foreachPar(1 to 20)(n =>
              plans.pay(testUser, if (n % 2 == 0) first.id else second.id, None, None).either
            )
        rest         <- plans.processDue(testUser, until)
        again        <- plans.processDue(testUser, until)
        transactions <- budgetServices.money.transactions(testUser, all.copy(limit = 500))
        views        <- plans.recurringTransactions(testUser)
        days          = (recurringTransactionId: RecurringTransactionId) =>
                 transactions
                   .filter(_.recurringTransactionId.contains(recurringTransactionId))
                   .flatMap(_.dueDate)
                   .sorted
        next = (recurringTransactionId: RecurringTransactionId) =>
                 views
                   .find(_.recurringTransaction.id == recurringTransactionId)
                   .map(_.recurringTransaction.nextIndex)
      } yield assertTrue(
        one == 100,
        again == 0,
        one + runs.sum + rest + paid.count(_.isRight) == transactions.size,
        // Without a gap from the first day on, and as many as the recurring transaction moved on
        List(first.id, second.id).forall(recurringTransactionId =>
          days(recurringTransactionId) == days(recurringTransactionId).indices
            .map(n => date(1, 1).plusDays(n.toLong))
            .toList &&
            next(recurringTransactionId).contains(days(recurringTransactionId).size) && days(
              recurringTransactionId
            ).size >= 70
        ),
        days(stopped.id).isEmpty
      )
    }
  ).provideLayer(TestServices.budget) @@ TestAspect.timeout(3.minutes)

}
