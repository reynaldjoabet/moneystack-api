package moneystack.service.budget

import java.time.LocalDate
import java.util.UUID

import zio.*
import zio.test.*

import moneystack.model.budget.*
import moneystack.model.budget.MoneyApi.{Filter, TransferPair}
import moneystack.model.money.CurrencyCode
import moneystack.model.text.Title
import moneystack.service.budget.MoneyService.{NewTransaction, NewWallet}
import moneystack.service.budget.PlanService.NewSchedule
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

  private val module = ZIO.service[TestServices.Budget]

  private def wallet(owner: Subject, name: Title, opening: Long = 0L) =
    module.flatMap(
      _.money.createWallet(owner, NewWallet(name, WalletKind.Checking, usd, Some(opening)))
    )

  private def expense(wallet: Wallet, amount: Long, date: LocalDate, title: Title) =
    NewTransaction(
      wallet.id,
      TxKind.Expense,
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
    expense(wallet, amount, date, title).copy(kind = TxKind.Income)

  private def csv(rows: String*) = ("date,description,amount" +: rows).mkString("", "\n", "\n")

  private def category(owner: Subject, name: String) =
    module.flatMap(_.money.categories(owner)).map(_.find(_.name == name).get)

  def spec = suite("budget, over Postgres")(
    test("a new wallet comes with the default categories") {
      val me = newUser
      for {
        _          <- wallet(me, Title("Main"))
        services   <- module
        categories <- services.money.categories(me)
      } yield assertTrue(categories.nonEmpty, categories.forall(_.ownerId == me))
    },
    test("refused: writing to a wallet shared read-only") {
      val (alice, bob) = (newUser, newUser)
      for {
        services <- module
        joint    <- wallet(alice, Title("Joint"))
        _        <- services.money.shareWallet(alice, joint.id, bob)
        _        <- services.money.acceptInvitation(bob, joint.id)
        seen     <- services.money.wallets(bob)
        err      <-
          services.money.addTransaction(bob, expense(joint, 100, date(1, 2), Title("sneaky"))).flip
      } yield assertTrue(
        seen.exists(v => v.wallet.id == joint.id && v.shared),
        err == BudgetError.WalletNotFound(joint.id)
      )
    },
    test("refused: another user's transaction can't be changed or deleted") {
      val (alice, bob) = (newUser, newUser)
      for {
        services    <- module
        mainWallet  <- wallet(alice, Title("Main"))
        transaction <-
          services.money.addTransaction(alice, expense(mainWallet, 500, date(2, 1), Title("Lunch")))
        refused <-
          services.money
            .updateTransaction(
              bob,
              transaction.id,
              expense(mainWallet, 1, date(2, 1), Title("Lunch"))
            )
            .flip
        del <- services.money.deleteTransaction(bob, transaction.id).flip
      } yield assertTrue(
        refused == BudgetError.TransactionNotFound(transaction.id),
        del == BudgetError.TransactionNotFound(transaction.id)
      )
    },
    test("balances follow transactions and transfers") {
      val me = newUser
      for {
        services <- module
        checking <- wallet(me, Title("Checking"), opening = 100_000)
        savings  <- wallet(me, Title("Savings"))
        _        <- services.money.addTransaction(
               me,
               expense(checking, 2_500, date(3, 1), Title("Groceries"))
             )
        _ <-
          services.money.addTransaction(
            me,
            expense(checking, 10_000, date(3, 2), Title("To savings"))
              .copy(kind = TxKind.Transfer, toWalletId = Some(savings.id))
          )
        balance <- services.insights.balances(me, date(3, 31), usd)
      } yield assertTrue(
        balance.wallets.find(_.walletId == checking.id).map(_.balanceMinor).contains(87_500L),
        balance.wallets.find(_.walletId == savings.id).map(_.balanceMinor).contains(10_000L),
        balance.netWorthMinor == 97_500L
      )
    },
    test("a deleted transaction can be restored once") {
      val me = newUser
      for {
        services    <- module
        mainWallet  <- wallet(me, Title("Main"))
        transaction <-
          services.money.addTransaction(me, expense(mainWallet, 700, date(4, 1), Title("Book")))
        _      <- services.money.deleteTransaction(me, transaction.id)
        trash  <- services.money.trash(me)
        back   <- services.money.restoreTransaction(me, transaction.id)
        again  <- services.money.restoreTransaction(me, transaction.id).flip
        listed <- services.money.transactions(
                    me,
                    moneystack.service.budget.MoneyService
                      .Filter(None, None, None, date(1, 1), date(12, 31), 100)
                  )
      } yield assertTrue(
        trash.map(_.transaction.id) == List(transaction.id),
        back.id == transaction.id,
        again == BudgetError.TransactionNotFound(transaction.id),
        listed.map(_.id) == List(transaction.id)
      )
    },
    test("refused: recording one schedule occurrence twice, from many requests at once") {
      val me = newUser
      for {
        services   <- module
        mainWallet <- wallet(me, Title("Main"))
        schedule   <- services.plans.createSchedule(
                      me,
                      NewSchedule(
                        ScheduleKind.Bill,
                        Title("Rent"),
                        mainWallet.id,
                        TxKind.Expense,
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
          ZIO.foreachPar(1 to 8)(_ => services.plans.pay(me, schedule.id, None, None).either)
        transactions <- services.money.transactions(
                          me,
                          moneystack.service.budget.MoneyService
                            .Filter(None, None, None, date(1, 1), date(12, 31), 100)
                        )
        paid = transactions.filter(_.scheduleId.contains(schedule.id)).flatMap(_.dueDate)
        // A request that reads the schedule after another one paid pays the next month, as it should; what must
        // not happen is one month recorded twice, or a success that recorded nothing.
      } yield assertTrue(
        paid.nonEmpty,
        paid.distinct == paid,
        results.count(_.isRight) == paid.size,
        results.collect { case Left(e) => e }.forall {
          case BudgetError.AlreadyRecorded(id, _) => id == schedule.id
          case _                                  => false
        }
      )
    },
    test("a CSV import skips rows already imported and can be undone") {
      val me  = newUser
      val csv = "date,description,amount\n2026-08-01,Coffee,-3.50\n2026-08-02,Tea,-2.00\n"
      for {
        services   <- module
        mainWallet <- wallet(me, Title("Main"))
        first      <- services.money.importCsv(me, mainWallet.id, csv, dryRun = false)
        second     <- services.money.importCsv(me, mainWallet.id, csv, dryRun = false)
        undone     <- services.money.undoImport(me, first.importId.get)
        left       <- services.money.transactions(
                  me,
                  moneystack.service.budget.MoneyService
                    .Filter(None, None, None, date(1, 1), date(12, 31), 100)
                )
      } yield assertTrue(
        first.imported == 2,
        second.imported == 0,
        second.duplicates == 2,
        undone == 2,
        left.isEmpty
      )
    },
    test("refused: undoing another user's import") {
      val (alice, bob) = (newUser, newUser)
      for {
        services   <- module
        mainWallet <- wallet(alice, Title("Main"))
        imported   <- services.money.importCsv(
                      alice,
                      mainWallet.id,
                      "date,description,amount\n2026-08-01,Coffee,-3.50\n",
                      dryRun = false
                    )
        err <- services.money.undoImport(bob, imported.importId.get).flip
      } yield assertTrue(err == BudgetError.ImportNotFound(imported.importId.get))
    },
    test(
      "imports wait for review, and two sides linked by many requests at once become one transfer"
    ) {
      val (me, other) = (newUser, newUser)
      val outCsv      = csv("2026-03-01,To savings,-50.00", "2026-03-02,Coffee,-3.50")
      val inCsv       = csv("2026-03-02,From checking,50.00")
      for {
        services     <- module
        checking     <- wallet(me, Title("Checking"), opening = 10_000)
        savings      <- wallet(me, Title("Savings"))
        _            <- services.money.importCsv(me, checking.id, outCsv, dryRun = false)
        _            <- services.money.importCsv(me, savings.id, inCsv, dryRun = false)
        review       <- services.money.review(me, 10)
        hidden       <- services.money.review(other, 10)
        found        <- services.money.transferSuggestions(me, Period(date(1, 1), date(12, 31)), 0, 10)
        pair          = TransferPair(found.head.expense.id, found.head.income.id)
        theirs       <- services.money.linkTransfers(other, List(pair))
        links        <- ZIO.foreachPar(1 to 8)(_ => services.money.linkTransfers(me, List(pair)))
        again        <- services.money.importCsv(me, checking.id, outCsv, dryRun = false)
        again2       <- services.money.importCsv(me, savings.id, inCsv, dryRun = false)
        transactions <- services.money.transactions(me, all)
        balance      <- services.insights.balances(me, date(12, 31), usd)
        coffee        = transactions.find(_.title == "Coffee").get
        stolen       <- services.money.markReviewed(other, List(coffee.id)).either
        done         <- services.money.markReviewed(me, List(coffee.id))
        twice        <- services.money.markReviewed(me, List(coffee.id))
        left         <- services.money.review(me, 10)
      } yield assertTrue(
        (review.waiting, review.items.count(_.transfer.isDefined)) == (3, 2),
        (hidden.waiting, hidden.items.size) == (0, 0),
        found.size == 1,
        theirs.linked == 0,
        links.map(_.linked).sum == 1,
        (again.imported, again2.imported) == (0, 0),
        transactions.size == 2,
        balance.wallets.map(w => w.walletId -> w.balanceMinor).toMap == Map(
          checking.id -> 4_650L,
          savings.id  -> 5_000L
        ),
        stolen.forall(_ == 0),
        (done, twice, left.waiting) == (1, 0, 0)
      )
    },
    test("a rejected pair isn't suggested until it is restored, and only its owner can say so") {
      val (me, other) = (newUser, newUser)
      val year        = Period(date(1, 1), date(12, 31))
      for {
        services <- module
        checking <- wallet(me, Title("Checking"))
        savings  <- wallet(me, Title("Savings"))
        out      <- services.money.addTransaction(me, expense(checking, 900, date(3, 1), Title("Out")))
        in       <- services.money.addTransaction(me, income(savings, 900, date(3, 1), Title("In")))
        pair      = TransferPair(out.id, in.id)
        foreign  <- services.money.rejectTransfers(other, List(pair))
        first    <- services.money.rejectTransfers(me, List(pair))
        second   <- services.money.rejectTransfers(me, List(pair))
        none     <- services.money.transferSuggestions(me, year, 0, 10)
        listed   <- services.money.rejectedTransfers(me)
        restored <- services.money.restoreRejected(other, pair).either
        _        <- services.money.restoreRejected(me, pair)
        one      <- services.money.transferSuggestions(me, year, 0, 10)
      } yield assertTrue(
        (foreign, first, second) == (0, 1, 0),
        none.isEmpty,
        listed.map(r => (r.expense.id, r.income.id)) == List((out.id, in.id)),
        restored.isLeft,
        one.map(x => (x.expense.id, x.income.id)) == List((out.id, in.id))
      )
    },
    test("bulk conversion to transfers counts first, says what it skipped, and the import can still be undone") {
      val (me, other) = (newUser, newUser)
      val statement   = csv("2026-03-02,From checking,50.00")
      for {
        services <- module
        checking <- wallet(me, Title("Checking"), opening = 10_000)
        savings  <- wallet(me, Title("Savings"))
        theirs   <- wallet(other, Title("Theirs"))
        report   <- services.money.importCsv(me, savings.id, statement, dryRun = false)
        in       <- services.money.transactions(me, all).map(_.head)
        already  <- services.money.addTransaction(
                     me,
                     expense(checking, 100, date(3, 3), Title("T"))
                       .copy(kind = TxKind.Transfer, toWalletId = Some(savings.id))
                   )
        ids      = List(in.id, already.id)
        refused <- services.money.toTransfers(me, ids, theirs.id, dryRun = false).flip
        preview <- services.money.toTransfers(me, ids, checking.id, dryRun = true)
        same    <- services.money.transactions(me, all).map(_.find(_.id == in.id).get)
        done    <- services.money.toTransfers(me, ids, checking.id, dryRun = false)
        after   <- services.money.transactions(me, all).map(_.find(_.id == in.id).get)
        again   <- services.money.importCsv(me, savings.id, statement, dryRun = false)
        undone  <- services.money.undoImport(me, report.importId.get)
      } yield assertTrue(
        refused == BudgetError.WalletNotFound(theirs.id),
        (preview.converted, preview.skipped, preview.applied) == (
          1,
          Map("already_transfer" -> 1),
          false
        ),
        same.kind == TxKind.Income,
        (done.converted, done.applied) == (1, true),
        (after.kind, after.walletId, after.toWalletId) == (
          TxKind.Transfer,
          checking.id,
          Some(savings.id)
        ),
        again.imported == 0,
        undone == 1
      )
    },
    test("default tags, split tags and split refunds are stored; tags filter transactions") {
      val (me, other) = (newUser, newUser)
      for {
        services   <- module
        mainWallet <- wallet(me, Title("Main"))
        food       <- category(me, "Groceries")
        pay        <- category(me, "Salary")
        work       <- services.money.createTag(me, Title("work"))
        trip       <- services.money.createTag(me, Title("trip"))
        theirs     <- services.money.createTag(other, Title("theirs"))
        before     <-
          services.money.addTransaction(
            me,
            expense(mainWallet, 1_000, date(2, 1), Title("Before")).copy(categoryId = Some(food.id))
          )
        foreign <- services.money.setDefaultTags(me, food.id, List(theirs.id), apply = false).flip
        notMine <- services.money.setDefaultTags(other, food.id, Nil, apply = true).flip
        set     <- services.money.setDefaultTags(me, food.id, List(work.id), apply = true)
        again   <- services.money.setDefaultTags(me, food.id, List(work.id), apply = true)
        after   <-
          services.money.addTransaction(
            me,
            expense(mainWallet, 2_000, date(2, 2), Title("After")).copy(categoryId = Some(food.id))
          )
        parts = List(
                  Split(food.id, 300, None, List(trip.id), Some(before.id)),
                  Split(pay.id, 200, None, Nil, None)
                )
        refund <- services.money.addTransaction(
                    me,
                    income(mainWallet, 500, date(2, 3), Title("Refund")).copy(splits = Some(parts))
                  )
        tagged <- services.money.transactions(me, all.copy(tags = List(trip.id)))
        rest   <- services.money.transactions(me, all.copy(excludedTags = List(trip.id)))
        _      <- services.money.deleteTransaction(me, refund.id)
        back   <- services.money.restoreTransaction(me, refund.id)
      } yield assertTrue(
        foreign == BudgetError.TagNotFound(theirs.id),
        notMine == BudgetError.CategoryNotFound(food.id),
        (set.updated, again.updated) == (1, 0),
        after.tags == List(work.id),
        tagged.map(x => (x.id, x.splits)) == List((refund.id, parts)),
        rest.map(x => (x.id, x.tags)).toSet == Set(
          (before.id, List(work.id)),
          (after.id, List(work.id))
        ),
        back.splits == parts
      )
    },
    test("refused: a new transaction in an archived category") {
      val me = newUser
      for {
        services   <- module
        mainWallet <- wallet(me, Title("Main"))
        food       <- category(me, "Groceries")
        _          <- services.money.setCategoryArchived(me, food.id, archived = true)
        err        <-
          services.money
            .addTransaction(
              me,
              expense(mainWallet, 1, date(2, 1), Title("After")).copy(categoryId = Some(food.id))
            )
            .flip
      } yield assertTrue(err == BudgetError.Invalid("category Groceries is archived"))
    },
    test("a moved payment is paid once on its new day, the next one keeps its own, and the calendar shows it") {
      val (me, other) = (newUser, newUser)
      for {
        services   <- module
        mainWallet <- wallet(me, Title("Main"), opening = 10_000)
        schedule   <- services.plans.createSchedule(
                      me,
                      NewSchedule(
                        ScheduleKind.Bill,
                        Title("Rent"),
                        mainWallet.id,
                        TxKind.Expense,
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
        notMine      <- services.plans.moveNext(other, schedule.id, Some(date(1, 28))).flip
        tooFar       <- services.plans.moveNext(me, schedule.id, Some(date(2, 28))).either
        _            <- services.plans.moveNext(me, schedule.id, Some(date(1, 28)))
        cal          <- services.plans.calendar(me, Period(date(1, 1), date(2, 28)), date(1, 5), usd)
        runs         <- ZIO.foreachPar(1 to 4)(_ => services.plans.processDue(me, date(1, 28)))
        transactions <- services.money.transactions(me, all)
        left         <- services.plans.schedules(me)
        waiting      <- services.money.review(me, 10)
      } yield assertTrue(
        notMine == BudgetError.ScheduleNotFound(schedule.id),
        tooFar.isLeft,
        cal.lowBalances.map(l => (l.date, l.balanceMinor)) == List((date(2, 28), -2_000L)),
        runs.sum == 1,
        transactions.map(x => (x.date, x.dueDate)) == List((date(1, 28), Some(date(1, 31)))),
        left.map(v => (v.nextDue, v.schedule.movedTo)) == List((Some(date(2, 28)), None)),
        waiting.waiting == 1
      )
    }
  ).provideLayer(TestServices.budget) @@ TestAspect.timeout(3.minutes)

}
