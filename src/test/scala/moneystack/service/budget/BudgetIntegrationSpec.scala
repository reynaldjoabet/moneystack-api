package moneystack.service.budget

import java.time.LocalDate
import java.util.UUID

import zio.*
import zio.test.*

import moneystack.model.budget.*
import moneystack.model.budget.MoneyApi.{Filter, TransferPair}
import moneystack.model.money.CurrencyCode
import moneystack.model.text.Title
import moneystack.model.Frequency
import moneystack.service.budget.BudgetPlanService.NewRecurringTransaction
import moneystack.service.budget.MoneyService.{NewTransaction, NewWallet}
import moneystack.testkit.TestServices
import resourceserver.model.jose.Subject

/**
  * The budget module over Postgres: who may see and change what, and the writes that must happen
  * once.
  */
object BudgetIntegrationSpec extends ZIOSpecDefault {

  given CanEqual[LocalDate, LocalDate] = CanEqual.derived

  private val usd                        = CurrencyCode.USD
  private def date(month: Int, day: Int) = LocalDate.of(2026, month, day)
  private def newUser                    = Subject.assume(UUID.randomUUID().toString)

  private val module = ZIO.service[TestServices.BudgetServices]

  private def wallet(owner: Subject, name: Title, opening: Long = 0L) =
    module.flatMap(
      _.money.createWallet(owner, NewWallet(name, WalletKind.Checking, usd, Some(opening)))
    )

  private def expense(wallet: Wallet, amount: Long, date: LocalDate, title: Title) =
    NewTransaction(
      wallet.id,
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

  private def income(wallet: Wallet, amount: Long, date: LocalDate, title: Title) =
    expense(wallet, amount, date, title).copy(kind = TransactionKind.Income)

  private def csv(rows: String*) = ("date,description,amount" +: rows).mkString("", "\n", "\n")

  private def category(owner: Subject, name: String) =
    module.flatMap(_.money.categories(owner)).map(_.find(_.name == name).get)

  def spec = suite("budget, over Postgres")(
    test("a new wallet comes with the default categories") {
      val me = newUser
      for {
        _              <- wallet(me, Title("Main"))
        budgetServices <- module
        categories     <- budgetServices.money.categories(me)
      } yield assertTrue(categories.nonEmpty, categories.forall(_.ownerId == me))
    },
    test("a refund is suggested the purchases it can be for, the same amount first") {
      val (me, other) = (newUser, newUser)
      for {
        budgetServices <- module
        mine           <- wallet(me, Title("Main"))
        theirs         <- wallet(other, Title("Theirs"))
        euros          <-
          budgetServices.money.createWallet(
            me,
            NewWallet(Title("Euros"), WalletKind.Checking, CurrencyCode.EUR, None)
          )
        add = (owner: Subject, newTransaction: NewTransaction) =>
                budgetServices.money.addTransaction(owner, newTransaction)
        near <- add(me, expense(mine, 9_000, date(6, 9), Title("near")))
        same <- add(me, expense(mine, 5_000, date(3, 1), Title("same amount")))
        far  <- add(me, expense(mine, 9_000, date(5, 1), Title("far")))
        _    <- add(me, expense(mine, 4_999, date(6, 9), Title("too small")))
        _    <- add(me, expense(mine, 5_000, date(6, 11), Title("after it")))
        _    <- add(
               me,
               expense(mine, 5_000, date(1, 1), Title("too long ago")).copy(date =
                 LocalDate.of(2025, 12, 9)
               )
             )
        _        <- add(me, expense(euros, 5_000, date(6, 9), Title("other currency")))
        _        <- add(me, income(mine, 5_000, date(6, 9), Title("also income")))
        _        <- add(other, expense(theirs, 5_000, date(6, 9), Title("somebody else's")))
        returned <- add(me, expense(mine, 5_000, date(6, 9), Title("refunded")))
        refund   <-
          add(
            me,
            income(mine, 5_000, date(6, 9), Title("a refund")).copy(refundOf = Some(returned.id))
          )
        money       <- add(me, income(mine, 5_000, date(6, 10), Title("money back")))
        found       <- budgetServices.money.refundSuggestions(me, money.id, 10)
        first       <- budgetServices.money.refundSuggestions(me, money.id, 1)
        backwards   <- budgetServices.money.refundSuggestions(me, near.id, 10)
        linked      <- budgetServices.money.refundSuggestions(me, refund.id, 10)
        paidBack    <- budgetServices.money.refundSuggestions(me, returned.id, 10)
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
    test(
      "payments that keep coming back are suggested as recurring transactions, once, and only the user's own"
    ) {
      val (me, other) = (newUser, newUser)
      val today       = date(6, 10)
      for {
        budgetServices <- module
        mine           <- wallet(me, Title("Main"))
        theirs         <- wallet(other, Title("Theirs"))
        monthly         = (owner: Subject, wallet: Wallet, title: Title, amounts: List[Long]) =>
                    ZIO.foreachDiscard(amounts.zipWithIndex)((amount, i) =>
                      budgetServices.money
                        .addTransaction(owner, expense(wallet, amount, date(3 + i, 5), title))
                    )
        _ <- monthly(me, mine, Title("Gym"), List(3_000, 3_000, 3_500, 3_500))
        _ <- monthly(me, mine, Title("Twice"), List(3_000, 3_000))
        _ <- monthly(me, mine, Title("Any amount"), List(1_000, 9_000, 2_000, 500))
        _ <- monthly(other, theirs, Title("Somebody else's"), List(3_000, 3_000, 3_000, 3_000))
        // Four times too, but on no steady days
        _ <- ZIO.foreachDiscard(List(date(5, 1), date(5, 3), date(5, 20), date(6, 1)))(day =>
               budgetServices.money.addTransaction(me, expense(mine, 2_000, day, Title("Food")))
             )
        // The titles of a bank differ in case only
        _           <- budgetServices.money.addTransaction(me, expense(mine, 3_500, date(2, 5), Title("GYM")))
        suggestions <- budgetServices.plans.recurringTransactionSuggestions(me, today, 10)
        suggestion   = suggestions.head
        _           <- budgetServices.plans.createRecurringTransaction(
               me,
               NewRecurringTransaction(
                 RecurringTransactionKind.Subscription,
                 suggestion.title,
                 suggestion.walletId,
                 suggestion.txKind,
                 suggestion.amountMinor,
                 suggestion.categoryId,
                 suggestion.payeeId,
                 None,
                 suggestion.frequency,
                 Some(suggestion.interval),
                 suggestion.nextDue,
                 None,
                 None,
                 None,
                 None
               )
             )
        afterwards <- budgetServices.plans.recurringTransactionSuggestions(me, today, 10)
      } yield assertTrue(
        suggestions.map(s => (s.title: String, s.count, s.amountMinor, s.nextDue)) ==
          List(("Gym", 5, 3_500L, date(7, 5))),
        suggestion.frequency == Frequency.Monthly,
        afterwards.isEmpty
      )
    },
    test("refused: writing to a wallet shared read-only") {
      val (alice, bob) = (newUser, newUser)
      for {
        budgetServices  <- module
        joint           <- wallet(alice, Title("Joint"))
        _               <- budgetServices.money.shareWallet(alice, joint.id, bob)
        _               <- budgetServices.money.acceptInvitation(bob, joint.id)
        seenWalletViews <- budgetServices.money.wallets(bob)
        budgetError     <-
          budgetServices.money
            .addTransaction(bob, expense(joint, 100, date(1, 2), Title("sneaky")))
            .flip
      } yield assertTrue(
        seenWalletViews.exists(v => v.wallet.id == joint.id && v.shared),
        budgetError == BudgetError.WalletNotFound(joint.id)
      )
    },
    test("refused: another user's transaction can't be changed or deleted") {
      val (alice, bob) = (newUser, newUser)
      for {
        budgetServices <- module
        mainWallet     <- wallet(alice, Title("Main"))
        transaction    <-
          budgetServices.money
            .addTransaction(alice, expense(mainWallet, 500, date(2, 1), Title("Lunch")))
        refusedBudgetError <-
          budgetServices.money
            .updateTransaction(
              bob,
              transaction.id,
              expense(mainWallet, 1, date(2, 1), Title("Lunch"))
            )
            .flip
        deletedBudgetError <- budgetServices.money.deleteTransaction(bob, transaction.id).flip
      } yield assertTrue(
        refusedBudgetError == BudgetError.TransactionNotFound(transaction.id),
        deletedBudgetError == BudgetError.TransactionNotFound(transaction.id)
      )
    },
    test("balances follow transactions and transfers") {
      val me = newUser
      for {
        budgetServices <- module
        checking       <- wallet(me, Title("Checking"), opening = 100_000)
        savings        <- wallet(me, Title("Savings"))
        _              <- budgetServices.money.addTransaction(
               me,
               expense(checking, 2_500, date(3, 1), Title("Groceries"))
             )
        _ <-
          budgetServices.money.addTransaction(
            me,
            expense(checking, 10_000, date(3, 2), Title("To savings"))
              .copy(kind = TransactionKind.Transfer, toWalletId = Some(savings.id))
          )
        balance <- budgetServices.insights.balances(me, date(3, 31), usd)
      } yield assertTrue(
        balance.wallets.find(_.walletId == checking.id).map(_.balanceMinor).contains(87_500L),
        balance.wallets.find(_.walletId == savings.id).map(_.balanceMinor).contains(10_000L),
        balance.netWorthMinor == 97_500L
      )
    },
    test("a deleted transaction can be restored once") {
      val me = newUser
      for {
        budgetServices <- module
        mainWallet     <- wallet(me, Title("Main"))
        transaction    <-
          budgetServices.money
            .addTransaction(me, expense(mainWallet, 700, date(4, 1), Title("Book")))
        _                   <- budgetServices.money.deleteTransaction(me, transaction.id)
        trash               <- budgetServices.money.trash(me)
        back                <- budgetServices.money.restoreTransaction(me, transaction.id)
        repeatedBudgetError <- budgetServices.money.restoreTransaction(me, transaction.id).flip
        listedTransactions  <- budgetServices.money.transactions(
                                me,
                                moneystack.service.budget.MoneyService
                                  .Filter(None, None, None, date(1, 1), date(12, 31), 100)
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
      val me = newUser
      for {
        budgetServices       <- module
        mainWallet           <- wallet(me, Title("Main"))
        recurringTransaction <- budgetServices.plans.createRecurringTransaction(
                                  me,
                                  NewRecurringTransaction(
                                    RecurringTransactionKind.Bill,
                                    Title("Rent"),
                                    mainWallet.id,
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
            budgetServices.plans.pay(me, recurringTransaction.id, None, None).either
          )
        transactions <- budgetServices.money.transactions(
                          me,
                          moneystack.service.budget.MoneyService
                            .Filter(None, None, None, date(1, 1), date(12, 31), 100)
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
      val me  = newUser
      val csv = "date,description,amount\n2026-08-01,Coffee,-3.50\n2026-08-02,Tea,-2.00\n"
      for {
        budgetServices         <- module
        mainWallet             <- wallet(me, Title("Main"))
        firstTransactionReport <-
          budgetServices.money.importCsv(me, mainWallet.id, csv, dryRun = false)
        secondTransactionReport <-
          budgetServices.money.importCsv(me, mainWallet.id, csv, dryRun = false)
        undone                <- budgetServices.money.undoImport(me, firstTransactionReport.importId.get)
        remainingTransactions <- budgetServices.money.transactions(
                                   me,
                                   moneystack.service.budget.MoneyService
                                     .Filter(None, None, None, date(1, 1), date(12, 31), 100)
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
        budgetServices  <- module
        mainWallet      <- wallet(alice, Title("Main"))
        csvImportReport <- budgetServices.money.importCsv(
                             alice,
                             mainWallet.id,
                             "date,description,amount\n2026-08-01,Coffee,-3.50\n",
                             dryRun = false
                           )
        budgetError <- budgetServices.money.undoImport(bob, csvImportReport.importId.get).flip
      } yield assertTrue(budgetError == BudgetError.ImportNotFound(csvImportReport.importId.get))
    },
    test(
      "imports wait for review, and two sides linked by many requests at once become one transfer"
    ) {
      val (me, other) = (newUser, newUser)
      val outCsv      = csv("2026-03-01,To savings,-50.00", "2026-03-02,Coffee,-3.50")
      val inCsv       = csv("2026-03-02,From checking,50.00")
      for {
        budgetServices       <- module
        checking             <- wallet(me, Title("Checking"), opening = 10_000)
        savings              <- wallet(me, Title("Savings"))
        _                    <- budgetServices.money.importCsv(me, checking.id, outCsv, dryRun = false)
        _                    <- budgetServices.money.importCsv(me, savings.id, inCsv, dryRun = false)
        review               <- budgetServices.money.review(me, 10)
        hidden               <- budgetServices.money.review(other, 10)
        foundTransferMatches <-
          budgetServices.money.transferSuggestions(me, Period(date(1, 1), date(12, 31)), 0, 10)
        pair =
          TransferPair(foundTransferMatches.head.expense.id, foundTransferMatches.head.income.id)
        theirLinkedTransfers <- budgetServices.money.linkTransfers(other, List(pair))
        linkedTransfers      <-
          ZIO.foreachPar(1 to 8)(_ => budgetServices.money.linkTransfers(me, List(pair)))
        repeatedImportReport <-
          budgetServices.money.importCsv(me, checking.id, outCsv, dryRun = false)
        again2           <- budgetServices.money.importCsv(me, savings.id, inCsv, dryRun = false)
        transactions     <- budgetServices.money.transactions(me, all)
        balance          <- budgetServices.insights.balances(me, date(12, 31), usd)
        coffeeTransaction = transactions.find(_.title == "Coffee").get
        stolen           <- budgetServices.money.markReviewed(other, List(coffeeTransaction.id)).either
        done             <- budgetServices.money.markReviewed(me, List(coffeeTransaction.id))
        twice            <- budgetServices.money.markReviewed(me, List(coffeeTransaction.id))
        remainingReview  <- budgetServices.money.review(me, 10)
      } yield assertTrue(
        (review.waiting, review.items.count(_.transfer.isDefined)) == (3, 2),
        (hidden.waiting, hidden.items.size) == (0, 0),
        foundTransferMatches.size == 1,
        theirLinkedTransfers.linked == 0,
        linkedTransfers.map(_.linked).sum == 1,
        (repeatedImportReport.imported, again2.imported) == (0, 0),
        transactions.size == 2,
        balance.wallets.map(w => w.walletId -> w.balanceMinor).toMap == Map(
          checking.id -> 4_650L,
          savings.id  -> 5_000L
        ),
        stolen.forall(_ == 0),
        (done, twice, remainingReview.waiting) == (1, 0, 0)
      )
    },
    test("a rejected pair isn't suggested until it is restored, and only its owner can say so") {
      val (me, other) = (newUser, newUser)
      val yearPeriod  = Period(date(1, 1), date(12, 31))
      for {
        budgetServices     <- module
        checking           <- wallet(me, Title("Checking"))
        savings            <- wallet(me, Title("Savings"))
        expenseTransaction <-
          budgetServices.money.addTransaction(me, expense(checking, 900, date(3, 1), Title("Out")))
        incomeTransaction <-
          budgetServices.money.addTransaction(me, income(savings, 900, date(3, 1), Title("In")))
        pair                     = TransferPair(expenseTransaction.id, incomeTransaction.id)
        foreign                 <- budgetServices.money.rejectTransfers(other, List(pair))
        first                   <- budgetServices.money.rejectTransfers(me, List(pair))
        second                  <- budgetServices.money.rejectTransfers(me, List(pair))
        noTransferMatches       <- budgetServices.money.transferSuggestions(me, yearPeriod, 0, 10)
        listedRejectedTransfers <- budgetServices.money.rejectedTransfers(me)
        restored                <- budgetServices.money.restoreRejected(other, pair).either
        _                       <- budgetServices.money.restoreRejected(me, pair)
        one                     <- budgetServices.money.transferSuggestions(me, yearPeriod, 0, 10)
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
      val (me, other) = (newUser, newUser)
      val statement   = csv("2026-03-02,From checking,50.00")
      for {
        budgetServices    <- module
        checking          <- wallet(me, Title("Checking"), opening = 10_000)
        savings           <- wallet(me, Title("Savings"))
        theirWallet       <- wallet(other, Title("Theirs"))
        importReport      <- budgetServices.money.importCsv(me, savings.id, statement, dryRun = false)
        incomeTransaction <- budgetServices.money.transactions(me, all).map(_.head)
        existingTransfer  <-
          budgetServices.money.addTransaction(
            me,
            expense(checking, 100, date(3, 3), Title("T"))
              .copy(kind = TransactionKind.Transfer, toWalletId = Some(savings.id))
          )
        transactionIds      = List(incomeTransaction.id, existingTransfer.id)
        refusedBudgetError <-
          budgetServices.money
            .convertToTransfers(me, transactionIds, theirWallet.id, dryRun = false)
            .flip
        previewBulkTransfer <-
          budgetServices.money.convertToTransfers(me, transactionIds, checking.id, dryRun = true)
        unchangedTransaction <-
          budgetServices.money.transactions(me, all).map(_.find(_.id == incomeTransaction.id).get)
        finishedBulkTransfer <-
          budgetServices.money.convertToTransfers(me, transactionIds, checking.id, dryRun = false)
        afterTransaction <-
          budgetServices.money.transactions(me, all).map(_.find(_.id == incomeTransaction.id).get)
        repeatedImportReport <-
          budgetServices.money.importCsv(me, savings.id, statement, dryRun = false)
        undone <- budgetServices.money.undoImport(me, importReport.importId.get)
      } yield assertTrue(
        refusedBudgetError == BudgetError.WalletNotFound(theirWallet.id),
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
        (afterTransaction.kind, afterTransaction.walletId, afterTransaction.toWalletId) == (
          TransactionKind.Transfer,
          checking.id,
          Some(savings.id)
        ),
        repeatedImportReport.imported == 0,
        undone == 1
      )
    },
    test("default tags, split tags and split refunds are stored; tags filter transactions") {
      val (me, other) = (newUser, newUser)
      for {
        budgetServices    <- module
        mainWallet        <- wallet(me, Title("Main"))
        food              <- category(me, "Groceries")
        salaryCategory    <- category(me, "Salary")
        work              <- budgetServices.money.createTag(me, Title("work"))
        trip              <- budgetServices.money.createTag(me, Title("trip"))
        theirTag          <- budgetServices.money.createTag(other, Title("theirs"))
        beforeTransaction <-
          budgetServices.money.addTransaction(
            me,
            expense(mainWallet, 1_000, date(2, 1), Title("Before")).copy(categoryId = Some(food.id))
          )
        foreign <-
          budgetServices.money.setDefaultTags(me, food.id, List(theirTag.id), apply = false).flip
        notMine             <- budgetServices.money.setDefaultTags(other, food.id, Nil, apply = true).flip
        set                 <- budgetServices.money.setDefaultTags(me, food.id, List(work.id), apply = true)
        repeatedDefaultTags <-
          budgetServices.money.setDefaultTags(me, food.id, List(work.id), apply = true)
        afterTransaction <-
          budgetServices.money.addTransaction(
            me,
            expense(mainWallet, 2_000, date(2, 2), Title("After")).copy(categoryId = Some(food.id))
          )
        splits = List(
                   Split(food.id, 300, None, List(trip.id), Some(beforeTransaction.id)),
                   Split(salaryCategory.id, 200, None, Nil, None)
                 )
        refund <- budgetServices.money.addTransaction(
                    me,
                    income(mainWallet, 500, date(2, 3), Title("Refund")).copy(splits = Some(splits))
                  )
        taggedTransactions <- budgetServices.money.transactions(me, all.copy(tags = List(trip.id)))
        restTransactions   <-
          budgetServices.money.transactions(me, all.copy(excludedTags = List(trip.id)))
        _    <- budgetServices.money.deleteTransaction(me, refund.id)
        back <- budgetServices.money.restoreTransaction(me, refund.id)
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
      val me = newUser
      for {
        budgetServices <- module
        mainWallet     <- wallet(me, Title("Main"))
        food           <- category(me, "Groceries")
        _              <- budgetServices.money.setCategoryArchived(me, food.id, archived = true)
        budgetError    <-
          budgetServices.money
            .addTransaction(
              me,
              expense(mainWallet, 1, date(2, 1), Title("After")).copy(categoryId = Some(food.id))
            )
            .flip
      } yield assertTrue(budgetError == BudgetError.Invalid("category Groceries is archived"))
    },
    test("a moved payment is paid once on its new day, the next one keeps its own, and the calendar shows it") {
      val (me, other) = (newUser, newUser)
      for {
        budgetServices       <- module
        mainWallet           <- wallet(me, Title("Main"), opening = 10_000)
        recurringTransaction <- budgetServices.plans.createRecurringTransaction(
                                  me,
                                  NewRecurringTransaction(
                                    RecurringTransactionKind.Bill,
                                    Title("Rent"),
                                    mainWallet.id,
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
          budgetServices.plans.moveNext(me, recurringTransaction.id, Some(date(2, 28))).either
        _                                  <- budgetServices.plans.moveNext(me, recurringTransaction.id, Some(date(1, 28)))
        cal                                <- budgetServices.plans.calendar(me, Period(date(1, 1), date(2, 28)), date(1, 5), usd)
        runs                               <- ZIO.foreachPar(1 to 4)(_ => budgetServices.plans.processDue(me, date(1, 28)))
        transactions                       <- budgetServices.money.transactions(me, all)
        remainingRecurringTransactionViews <- budgetServices.plans.recurringTransactions(me)
        waiting                            <- budgetServices.money.review(me, 10)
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
      val me                                             = newUser
      def daily(title: String, wallet: Wallet, day: Int) = NewRecurringTransaction(
        RecurringTransactionKind.Bill,
        Title.assume(title),
        wallet.id,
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
        budgetServices <- module
        plans           = budgetServices.plans
        mainWallet     <- wallet(me, Title("Main"))
        first          <- plans.createRecurringTransaction(me, daily("A", mainWallet, 1))
        second         <- plans.createRecurringTransaction(me, daily("B", mainWallet, 1))
        stopped        <- plans.createRecurringTransaction(me, daily("C", mainWallet, 1))
        _              <- plans.setRecurringTransactionActive(me, stopped.id, active = false)
        one            <- plans.processDue(me, until)
        // Together with payments by hand. An error is fine for these, a deadlock would be a defect
        (runs, paid) <-
          ZIO.foreachPar(1 to 8)(_ => plans.processDue(me, until)) <&>
            ZIO.foreachPar(1 to 20)(n =>
              plans.pay(me, if (n % 2 == 0) first.id else second.id, None, None).either
            )
        rest         <- plans.processDue(me, until)
        again        <- plans.processDue(me, until)
        transactions <- budgetServices.money.transactions(me, all.copy(limit = 500))
        views        <- plans.recurringTransactions(me)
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
