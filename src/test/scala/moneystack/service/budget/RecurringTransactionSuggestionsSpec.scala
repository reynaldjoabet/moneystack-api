package moneystack.service.budget

import java.time.LocalDate
import java.util.UUID

import zio.*
import zio.test.*

import moneystack.http.request.budget.{
  CreateBudgetAccountRequest,
  CreatePayeeRequest,
  CreateRecurringTransactionRequest,
  CreateRejectedRecurringTransactionRequest,
  Filter,
  SaveTransactionRequest
}
import moneystack.model.{Frequency, Title}
import moneystack.model.budget.*
import moneystack.model.error.BudgetError
import moneystack.model.money.CurrencyCode
import moneystack.testkit.{BudgetServices, JavaTimeEquality, TestServices}
import resourceserver.model.jose.Subject

/**
  * What is suggested as a recurring transaction, over Postgres, and what happens when a suggestion
  * is accepted or rejected.
  */
object RecurringTransactionSuggestionsSpec extends ZIOSpecDefault with JavaTimeEquality {

  private def date(month: Int, day: Int) = LocalDate.of(2026, month, day)
  private def newUser                    = Subject.assume(UUID.randomUUID().toString)

  private val module = ZIO.service[BudgetServices]

  private def budgetAccount(owner: Subject, name: Title) =
    module.flatMap(
      _.money.createBudgetAccount(
        owner,
        CreateBudgetAccountRequest(name, BudgetAccountKind.Checking, CurrencyCode.USD, None)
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

  private def income(budgetAccount: BudgetAccount, amount: Long, date: LocalDate, title: Title) =
    expense(budgetAccount, amount, date, title).copy(kind = TransactionKind.Income)

  private def all = Filter(None, None, None, date(1, 1), date(12, 31), 100)

  private def pay(
      owner: Subject,
      budgetAccount: BudgetAccount,
      title: Title,
      amount: Long,
      days: List[LocalDate]
  ) =
    module.flatMap(budgetServices =>
      ZIO.foreach(days)(day =>
        budgetServices.money.addTransaction(owner, expense(budgetAccount, amount, day, title))
      )
    )

  private def suggestionsOf(owner: Subject, today: LocalDate, limit: Int = 50) =
    module.flatMap(_.plans.recurringTransactionSuggestions(owner, today, limit))

  private def titles(suggestions: List[RecurringTransactionSuggestion]): Set[String] =
    suggestions.map(_.title: String).toSet

  /**
    * The recurring transaction of a suggestion, with the payments it was found by.
    */
  private def accepted(suggestion: RecurringTransactionSuggestion) =
    CreateRecurringTransactionRequest(
      RecurringTransactionKind.Subscription,
      suggestion.title,
      suggestion.budgetAccountId,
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
      None,
      pastTransactionIds = Some(suggestion.transactionIds)
    )

  private def rejected(suggestion: RecurringTransactionSuggestion) =
    CreateRejectedRecurringTransactionRequest(
      suggestion.budgetAccountId,
      suggestion.txKind,
      suggestion.payeeId,
      suggestion.title,
      suggestion.amountMinor
    )

  def spec = suite("suggested recurring transactions, over Postgres")(
    test(
      "payments that keep coming back are suggested as recurring transactions, once, and only the user's own"
    ) {
      val (testUser, otherUser) = (newUser, newUser)
      val today                 = date(6, 10)
      for {
        budgetServices     <- module
        mainBudgetAccount  <- budgetAccount(testUser, Title("Main"))
        otherBudgetAccount <- budgetAccount(otherUser, Title("Theirs"))
        monthly             =
          (owner: Subject, budgetAccount: BudgetAccount, title: Title, amounts: List[Long]) =>
            ZIO.foreachDiscard(amounts.zipWithIndex)((amount, i) =>
              budgetServices.money
                .addTransaction(owner, expense(budgetAccount, amount, date(3 + i, 5), title))
            )
        _ <- monthly(testUser, mainBudgetAccount, Title("Gym"), List(3_000, 3_000, 3_500, 3_500))
        _ <- monthly(testUser, mainBudgetAccount, Title("Twice"), List(3_000, 3_000))
        _ <-
          monthly(testUser, mainBudgetAccount, Title("Any amount"), List(1_000, 9_000, 2_000, 500))
        _ <- monthly(
               otherUser,
               otherBudgetAccount,
               Title("Somebody else's"),
               List(3_000, 3_000, 3_000, 3_000)
             )
        // Four times too, but on no steady days
        _ <-
          ZIO.foreachDiscard(List(date(5, 1), date(5, 3), date(5, 20), date(6, 1)))(day =>
            budgetServices.money
              .addTransaction(testUser, expense(mainBudgetAccount, 2_000, day, Title("Food")))
          )
        // The titles of a bank differ in case only
        _ <- budgetServices.money.addTransaction(
               testUser,
               expense(mainBudgetAccount, 3_500, date(2, 5), Title("GYM"))
             )
        suggestions <- budgetServices.plans.recurringTransactionSuggestions(testUser, today, 10)
        suggestion   = suggestions.head
        _           <-
          budgetServices.plans.createRecurringTransaction(
            testUser,
            CreateRecurringTransactionRequest(
              RecurringTransactionKind.Subscription,
              suggestion.title,
              suggestion.budgetAccountId,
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
        afterwards <- budgetServices.plans.recurringTransactionSuggestions(testUser, today, 10)
      } yield assertTrue(
        suggestions.map(s => (s.title: String, s.count, s.amountMinor, s.nextDue)) ==
          List(("Gym", 5, 3_500L, date(7, 5))),
        suggestion.frequency == Frequency.Monthly,
        afterwards.isEmpty
      )
    },
    test(
      "a payment that is missed, made twice or has a new number each time is still suggested, and so are two plans of one payee"
    ) {
      val testUser = newUser
      val today    = date(6, 20)
      for {
        budgetServices    <- module
        mainBudgetAccount <- budgetAccount(testUser, Title("Main"))
        apple             <-
          budgetServices.money.createPayee(testUser, CreatePayeeRequest(Title("Apple"), None, None))
        addTransaction = (saveTransactionRequest: SaveTransactionRequest) =>
                           budgetServices.money.addTransaction(testUser, saveTransactionRequest)
        pay =
          (title: Title, amount: Long, days: List[LocalDate]) =>
            ZIO.foreachDiscard(days)(day =>
              addTransaction(expense(mainBudgetAccount, amount, day, title))
            )
        payApple =
          (title: Title, amount: Long, days: List[LocalDate]) =>
            ZIO.foreachDiscard(days)(day =>
              addTransaction(
                expense(mainBudgetAccount, amount, day, title).copy(payeeId = Some(apple.id))
              )
            )
        monthly = (day: Int) => (1 to 6).toList.map(month => date(month, day))
        _      <- pay(Title("Missed one"), 1_000, monthly(1).filterNot(_ == date(3, 1)))
        _      <- pay(Title("Paid twice"), 1_000, date(4, 2) :: monthly(2))
        _      <-
          ZIO.foreachDiscard(monthly(3).zipWithIndex)((day, i) =>
            addTransaction(
              expense(
                mainBudgetAccount,
                1_000,
                day,
                Title.either(s"Ref ${1234560 + i} $day").toOption.get
              )
            )
          )
        _ <- payApple(Title("Cloud"), 299, monthly(4))
        _ <- payApple(Title("Music"), 1_099, monthly(18))
        // Closer in price, half a month apart: together they would look like every two weeks
        _ <- pay(Title("Phones"), 999, monthly(1))
        _ <- pay(Title("Phones"), 1_099, monthly(16))
        // One plan that became dearer
        _ <- pay(Title("Dearer"), 999, monthly(8).take(3))
        _ <- pay(Title("Dearer"), 1_199, monthly(8).drop(3))
        _ <- pay(Title("Water"), 5_000, List(date(1, 5).minusMonths(4), date(1, 5), date(5, 5)))
        _ <- pay(Title("Київстар"), 1_000, monthly(6))
        _ <- pay(Title("100001"), 1_000, monthly(7))
        // None of these has a rhythm
        _ <- pay(Title("Coffee"), 400, (0 to 40).toList.map(n => today.minusDays(2L * n)))
        _ <- pay(
               Title("Now and then"),
               1_000,
               List(date(1, 1), date(1, 20), date(3, 1), date(3, 31), date(6, 1))
             )
        _           <- pay(Title("Half are out of step"), 1_000, monthly(1) ++ monthly(12).take(3))
        suggestions <- budgetServices.plans.recurringTransactionSuggestions(testUser, today, 50)
      } yield assertTrue(
        suggestions
          .map(s => (s.title: String, s.amountMinor, s.frequency, s.interval, s.count))
          .toSet == Set(
          ("Missed one", 1_000L, Frequency.Monthly, 1, 5),
          ("Paid twice", 1_000L, Frequency.Monthly, 1, 7),
          ("Ref 1234565 2026-06-03", 1_000L, Frequency.Monthly, 1, 6),
          ("Cloud", 299L, Frequency.Monthly, 1, 6),
          ("Music", 1_099L, Frequency.Monthly, 1, 6),
          ("Phones", 999L, Frequency.Monthly, 1, 6),
          ("Phones", 1_099L, Frequency.Monthly, 1, 6),
          ("Dearer", 1_199L, Frequency.Monthly, 1, 6),
          ("Water", 5_000L, Frequency.Monthly, 4, 3),
          ("Київстар", 1_000L, Frequency.Monthly, 1, 6),
          ("100001", 1_000L, Frequency.Monthly, 1, 6)
        ),
        suggestions.size == 11,
        // One for each day, the newest first
        suggestions
          .find(_.title == Title("Paid twice"))
          .exists(s => s.transactionIds.distinct.size == 6)
      )
    },
    test("an accepted suggestion takes its payments over, and another plan of the payee is still suggested") {
      val testUser = newUser
      val today    = date(6, 20)
      for {
        budgetServices    <- module
        mainBudgetAccount <- budgetAccount(testUser, Title("Main"))
        apple             <-
          budgetServices.money.createPayee(testUser, CreatePayeeRequest(Title("Apple"), None, None))
        pay =
          (title: Title, amount: Long, months: List[Int]) =>
            ZIO.foreach(months)(month =>
              budgetServices.money.addTransaction(
                testUser,
                expense(mainBudgetAccount, amount, date(month, 4), title)
                  .copy(payeeId = Some(apple.id))
              )
            )
        cloudTransactions    <- pay(Title("Cloud"), 299, List(1, 2, 3, 4, 5, 6))
        _                    <- pay(Title("Music"), 1_099, List(1, 2, 3, 4, 5, 6))
        suggestions          <- budgetServices.plans.recurringTransactionSuggestions(testUser, today, 10)
        suggestion            = suggestions.find(_.amountMinor == 299).get
        recurringTransaction <-
          budgetServices.plans.createRecurringTransaction(testUser, accepted(suggestion))
        afterwards        <- budgetServices.plans.recurringTransactionSuggestions(testUser, today, 10)
        transactions      <- budgetServices.money.transactions(testUser, all)
        linkedTransactions =
          transactions.filter(_.recurringTransactionId.contains(recurringTransaction.id))
        secondBudgetError <-
          budgetServices.plans.createRecurringTransaction(testUser, accepted(suggestion)).flip
        nextPayment <- budgetServices.plans.pay(testUser, recurringTransaction.id, None, None)
      } yield assertTrue(
        suggestion.transactionIds == cloudTransactions.reverse.map(_.id),
        linkedTransactions.map(_.id).toSet == cloudTransactions.map(_.id).toSet,
        linkedTransactions.forall(transaction => transaction.dueDate.contains(transaction.date)),
        afterwards.map(_.amountMinor) == List(1_099L),
        secondBudgetError match { case BudgetError.Invalid(_) => true; case _ => false },
        nextPayment.dueDate.contains(date(7, 4))
      )
    },
    test("refused: past payments that aren't the owner's or can't be one of it, and then nothing is made") {
      val (testUser, otherUser) = (newUser, newUser)
      for {
        budgetServices      <- module
        mainBudgetAccount   <- budgetAccount(testUser, Title("Main"))
        secondBudgetAccount <- budgetAccount(testUser, Title("Second"))
        otherBudgetAccount  <- budgetAccount(otherUser, Title("Theirs"))
        addedId              = (owner: Subject, saveTransactionRequest: SaveTransactionRequest) =>
                    budgetServices.money.addTransaction(owner, saveTransactionRequest).map(_.id)
        gymId                 <- addedId(testUser, expense(mainBudgetAccount, 500, date(1, 1), Title("Gym")))
        sameDayId             <- addedId(testUser, expense(mainBudgetAccount, 500, date(1, 1), Title("Gym")))
        incomeId              <- addedId(testUser, income(mainBudgetAccount, 500, date(1, 2), Title("Gym")))
        afterStartId          <- addedId(testUser, expense(mainBudgetAccount, 500, date(3, 1), Title("Gym")))
        otherBudgetAccountsId <-
          addedId(testUser, expense(secondBudgetAccount, 500, date(1, 3), Title("Gym")))
        otherUsersId <-
          addedId(otherUser, expense(otherBudgetAccount, 500, date(1, 4), Title("Gym")))
        createWith = (transactionIds: List[TransactionId]) =>
                       budgetServices.plans.createRecurringTransaction(
                         testUser,
                         CreateRecurringTransactionRequest(
                           RecurringTransactionKind.Bill,
                           Title("Gym"),
                           mainBudgetAccount.id,
                           TransactionKind.Expense,
                           500,
                           None,
                           None,
                           None,
                           Frequency.Monthly,
                           None,
                           date(3, 1),
                           None,
                           None,
                           None,
                           None,
                           pastTransactionIds = Some(transactionIds)
                         )
                       )
        invalidBudgetErrors <- ZIO.foreach(List(sameDayId, incomeId, afterStartId))(id =>
                                 createWith(List(gymId, id)).flip
                               )
        notFoundBudgetErrors <-
          ZIO.foreach(List(otherBudgetAccountsId, otherUsersId))(id =>
            createWith(List(gymId, id)).flip
          )
        tooManyBudgetError <-
          createWith(List.fill(121)(TransactionId.assume(UUID.randomUUID()))).flip
        viewsAfterRefusals        <- budgetServices.plans.recurringTransactions(testUser)
        transactionsAfterRefusals <- budgetServices.money.transactions(testUser, all)
        _                         <- createWith(List(gymId, gymId))
        transactionsAfterwards    <- budgetServices.money.transactions(testUser, all)
      } yield assertTrue(
        invalidBudgetErrors.forall { case BudgetError.Invalid(_) => true; case _ => false },
        notFoundBudgetErrors == List(otherBudgetAccountsId, otherUsersId).map(
          BudgetError.TransactionNotFound(_)
        ),
        tooManyBudgetError == BudgetError.Invalid("at most 120 past transactions"),
        viewsAfterRefusals.isEmpty,
        transactionsAfterRefusals.forall(_.recurringTransactionId.isEmpty),
        transactionsAfterwards.filter(_.recurringTransactionId.isDefined).map(_.id) == List(gymId)
      )
    },
    test("a rejected suggestion stays away until it is restored, and only for that user") {
      val (testUser, otherUser) = (newUser, newUser)
      val today                 = date(6, 10)
      for {
        budgetServices    <- module
        mainBudgetAccount <- budgetAccount(testUser, Title("Main"))
        pay                = (amount: Long, days: List[LocalDate]) =>
                ZIO.foreachDiscard(days)(day =>
                  budgetServices.money.addTransaction(
                    testUser,
                    expense(mainBudgetAccount, amount, day, Title("Shop"))
                  )
                )
        _                 <- pay(1_000, List(date(3, 5), date(4, 5), date(5, 5), date(6, 5)))
        currentSuggestions =
          budgetServices.plans.recurringTransactionSuggestions(testUser, today, 10)
        suggestions <- currentSuggestions
        reject       = (owner: Subject, suggestion: RecurringTransactionSuggestion) =>
                   budgetServices.plans.rejectRecurringTransaction(owner, rejected(suggestion))
        rejectedRecurringTransaction <- reject(testUser, suggestions.head)
        rejectedAgain                <- reject(testUser, suggestions.head)
        suggestionsAfterRejecting    <- currentSuggestions
        ownRejected                  <- budgetServices.plans.rejectedRecurringTransactions(testUser)
        // Something else at the same shop is still suggested
        _                       <- pay(9_000, List(date(3, 9), date(4, 9), date(5, 9), date(6, 9)))
        suggestionsAfterAnother <- currentSuggestions
        otherUserBudgetError    <- reject(otherUser, suggestions.head).flip
        otherUsersRejected      <- budgetServices.plans.rejectedRecurringTransactions(otherUser)
        restoreBudgetError      <-
          budgetServices.plans
            .restoreRejectedRecurringTransaction(otherUser, rejectedRecurringTransaction.id)
            .flip
        ownRejectedAfterwards <- budgetServices.plans.rejectedRecurringTransactions(testUser)
        _                     <- budgetServices.plans.restoreRejectedRecurringTransaction(
               testUser,
               rejectedRecurringTransaction.id
             )
        suggestionsAfterRestoring <- currentSuggestions
        secondRestoreBudgetError  <-
          budgetServices.plans
            .restoreRejectedRecurringTransaction(testUser, rejectedRecurringTransaction.id)
            .flip
      } yield assertTrue(
        suggestions.size == 1,
        rejectedAgain.id == rejectedRecurringTransaction.id,
        suggestionsAfterRejecting.isEmpty,
        ownRejected.map(_.id) == List(rejectedRecurringTransaction.id),
        suggestionsAfterAnother.map(_.amountMinor) == List(9_000L),
        otherUserBudgetError == BudgetError.BudgetAccountNotFound(mainBudgetAccount.id),
        otherUsersRejected.isEmpty,
        restoreBudgetError == BudgetError.RejectedRecurringTransactionNotFound(
          rejectedRecurringTransaction.id
        ),
        ownRejectedAfterwards.size == 1,
        suggestionsAfterRestoring.map(_.amountMinor).toSet == Set(1_000L, 9_000L),
        secondRestoreBudgetError == BudgetError.RejectedRecurringTransactionNotFound(
          rejectedRecurringTransaction.id
        )
      )
    },
    test("every rhythm is found, for income too, and when a bank is some days late") {
      val testUser = newUser
      val today    = date(6, 20)
      // The last payment, and the days back to each one before it
      val rhythms = List(
        ("Weekly", List(7, 7, 7), Frequency.Weekly, 1),
        ("Every two weeks", List(14, 14, 14), Frequency.Weekly, 2),
        ("Two weeks, late", List(13, 15, 14), Frequency.Weekly, 2),
        ("Every four weeks", List(28, 28, 28), Frequency.Weekly, 4),
        ("Monthly", List(31, 30, 31, 28), Frequency.Monthly, 1),
        ("Monthly, late", List(33, 28, 32, 27), Frequency.Monthly, 1),
        ("Every two months", List(61, 59, 62), Frequency.Monthly, 2),
        ("Quarterly", List(92, 90, 92), Frequency.Monthly, 3),
        ("Every four months", List(120, 123), Frequency.Monthly, 4),
        ("Every six months", List(181, 184), Frequency.Monthly, 6),
        ("Yearly", List(365, 365), Frequency.Yearly, 1)
      )
      for {
        budgetServices    <- module
        mainBudgetAccount <- budgetAccount(testUser, Title("Main"))
        _                 <- ZIO.foreachDiscard(rhythms) { (title, gaps, _, _) =>
               val days = gaps.scanLeft(date(6, 15))((day, gap) => day.minusDays(gap.toLong))
               pay(testUser, mainBudgetAccount, Title.assume(title), 1_000, days)
             }
        _ <- ZIO.foreachDiscard((1 to 5).toList)(month =>
               budgetServices.money.addTransaction(
                 testUser,
                 income(
                   mainBudgetAccount,
                   300_000,
                   date(month, 1).plusMonths(1).minusDays(1),
                   Title("Salary")
                 )
               )
             )
        suggestions <- suggestionsOf(testUser, today)
        salary       = suggestions.filter(_.title == Title("Salary"))
      } yield assertTrue(
        suggestions
          .filterNot(_.title == Title("Salary"))
          .map(s => (s.title: String, s.frequency, s.interval))
          .toSet ==
          rhythms.map((title, _, frequency, interval) => (title, frequency, interval)).toSet,
        salary.map(s => (s.txKind, s.frequency, s.count)) ==
          List((TransactionKind.Income, Frequency.Monthly, 5))
      )
    },
    test("not suggested: what has no rhythm, has stopped or is too rare, and what is no payment of the user") {
      val testUser = newUser
      val today    = date(6, 20)
      val monthly  = (1 to 6).toList.map(month => date(month, 10))
      for {
        budgetServices        <- module
        mainBudgetAccount     <- budgetAccount(testUser, Title("Main"))
        savingsBudgetAccount  <- budgetAccount(testUser, Title("Savings"))
        archivedBudgetAccount <- budgetAccount(testUser, Title("Closed"))
        _                     <- pay(testUser, archivedBudgetAccount, Title("Of an archived account"), 1_000, monthly)
        _                     <- budgetServices.money.setBudgetAccountArchived(
               testUser,
               archivedBudgetAccount.id,
               archived = true
             )
        _ <- pay(testUser, mainBudgetAccount, Title("Two times"), 1_000, monthly.takeRight(2))
        _ <- pay(
               testUser,
               mainBudgetAccount,
               Title("Two in each account"),
               1_000,
               monthly.takeRight(2)
             )
        _ <-
          pay(
            testUser,
            savingsBudgetAccount,
            Title("Two in each account"),
            1_000,
            monthly.takeRight(2)
          )
        _ <- pay(
               testUser,
               mainBudgetAccount,
               Title("Three on one day"),
               1_000,
               List.fill(3)(date(6, 1))
             )
        // 3, 45, 7 and 60 days
        _ <- pay(
               testUser,
               mainBudgetAccount,
               Title("Irregular"),
               1_000,
               List(0, 3, 48, 55, 115).map(n => date(6, 15).minusDays(n.toLong))
             )
        _ <-
          pay(
            testUser,
            mainBudgetAccount,
            Title("Stopped"),
            1_000,
            monthly.take(4).map(_.minusMonths(1))
          )
        _ <- pay(
               testUser,
               mainBudgetAccount,
               Title("In the future"),
               1_000,
               (1 to 4).toList.map(n => today.plusMonths(n.toLong))
             )
        _ <- pay(
               testUser,
               mainBudgetAccount,
               Title("Long ago"),
               1_000,
               (1 to 6).toList.map(month => LocalDate.of(2023, month, 1))
             )
        _ <- pay(
               testUser,
               mainBudgetAccount,
               Title("Every three days"),
               1_000,
               (0 to 20).toList.map(n => today.minusDays(3L * n))
             )
        // The two only look alike without their amounts
        _ <-
          pay(testUser, mainBudgetAccount, Title("Any amount"), 1_000, List(date(2, 1), date(4, 1)))
        _ <-
          pay(
            testUser,
            mainBudgetAccount,
            Title("Any amount"),
            2_100,
            List(date(3, 1), date(5, 1), date(6, 1))
          )
        _ <- ZIO.foreachDiscard(monthly)(day =>
               budgetServices.money.addTransaction(
                 testUser,
                 expense(mainBudgetAccount, 1_000, day, Title("Transfer"))
                   .copy(
                     kind = TransactionKind.Transfer,
                     toBudgetAccountId = Some(savingsBudgetAccount.id)
                   )
               )
             )
        // The third payment is gone
        deleted     <- pay(testUser, mainBudgetAccount, Title("Deleted"), 1_000, monthly.takeRight(3))
        _           <- budgetServices.money.deleteTransaction(testUser, deleted.head.id)
        suggestions <- suggestionsOf(testUser, today)
        none        <- suggestionsOf(newUser, today)
      } yield assertTrue(titles(suggestions) == Set.empty[String], none.isEmpty)
    },
    test(
      "the most frequent suggestion comes first, with what the last payment had, up to the limit"
    ) {
      val testUser = newUser
      val today    = date(6, 20)
      for {
        budgetServices    <- module
        mainBudgetAccount <- budgetAccount(testUser, Title("Main"))
        categories        <- budgetServices.money.categories(testUser)
        category           = categories.find(_.kind != CategoryKind.Income).get
        shop              <-
          budgetServices.money.createPayee(testUser, CreatePayeeRequest(Title("Shop"), None, None))
        _ <-
          pay(testUser, mainBudgetAccount, Title("Three"), 1_000, (4 to 6).toList.map(date(_, 1)))
        _ <- pay(testUser, mainBudgetAccount, Title("Five"), 1_000, (2 to 6).toList.map(date(_, 1)))
        _ <-
          pay(
            testUser,
            mainBudgetAccount,
            Title("Four, older"),
            1_000,
            (3 to 6).toList.map(date(_, 1))
          )
        _ <-
          pay(
            testUser,
            mainBudgetAccount,
            Title("Four, newer"),
            1_000,
            (3 to 6).toList.map(date(_, 2))
          )
        // One payee, though the titles and the category change
        _ <- ZIO.foreachDiscard((1 to 6).toList)(month =>
               budgetServices.money.addTransaction(
                 testUser,
                 expense(
                   mainBudgetAccount,
                   1_000L + month,
                   date(month, 3),
                   Title.assume(s"Order of month $month")
                 )
                   .copy(payeeId = Some(shop.id), categoryId = Option.when(month == 6)(category.id))
               )
             )
        suggestions <- suggestionsOf(testUser, today)
        two         <- suggestionsOf(testUser, today, limit = 2)
        first        = suggestions.head
      } yield assertTrue(
        suggestions.map(_.title: String) ==
          List("Order of month 6", "Five", "Four, newer", "Four, older", "Three"),
        two.map(_.title: String) == List("Order of month 6", "Five"),
        first.payeeId.contains(shop.id),
        first.categoryId.contains(category.id),
        first.amountMinor == 1_006,
        first.currency == CurrencyCode.USD,
        first.lastDate == date(6, 3),
        first.nextDue == date(7, 3)
      )
    },
    test("one of four gaps may be out of step, and no more") {
      val testUser = newUser
      val today    = date(6, 20)
      for {
        mainBudgetAccount <- budgetAccount(testUser, Title("Main"))
        _                 <- pay(
               testUser,
               mainBudgetAccount,
               Title("One of four"),
               1_000,
               List(1, 2, 4, 5, 6).map(date(_, 1))
             )
        _ <- pay(
               testUser,
               mainBudgetAccount,
               Title("One of three"),
               1_000,
               List(date(1, 1), date(3, 1), date(4, 1), date(5, 1)).map(_.plusMonths(1))
             )
        _ <- pay(
               testUser,
               mainBudgetAccount,
               Title("Two of five"),
               1_000,
               date(1, 1).minusMonths(2) :: List(1, 3, 4, 5, 6).map(date(_, 1))
             )
        suggestions <- suggestionsOf(testUser, today)
      } yield assertTrue(titles(suggestions) == Set("One of four"))
    },
    test(
      "a price that went up a lot replaces the old one, and the largest amounts are no problem"
    ) {
      val testUser = newUser
      val today    = date(6, 20)
      for {
        mainBudgetAccount <- budgetAccount(testUser, Title("Main"))
        _                 <- pay(
               testUser,
               mainBudgetAccount,
               Title("Streaming"),
               999,
               (1 to 3).toList.map(date(_, 5).minusMonths(3))
             )
        _ <- pay(
               testUser,
               mainBudgetAccount,
               Title("Streaming"),
               4_999,
               (3 to 6).toList.map(date(_, 5))
             )
        _ <-
          pay(
            testUser,
            mainBudgetAccount,
            Title("Huge"),
            Long.MaxValue,
            (3 to 6).toList.map(date(_, 5))
          )
        suggestions    <- suggestionsOf(testUser, today)
        huge            = suggestions.find(_.title == Title("Huge")).get
        budgetServices <- module
        _              <- budgetServices.plans.rejectRecurringTransaction(testUser, rejected(huge))
        afterwards     <- suggestionsOf(testUser, today)
      } yield assertTrue(
        suggestions.map(s => (s.title: String, s.amountMinor)).toSet ==
          Set(("Streaming", 4_999L), ("Huge", Long.MaxValue)),
        titles(afterwards) == Set("Streaming")
      )
    },
    test("what comes after an accepted suggestion isn't suggested, also under another title or when stopped") {
      val testUser = newUser
      val monthly  = (1 to 4).toList.map(month => date(month, 5))
      val later    = (5 to 9).toList.map(month => date(month, 5))
      for {
        budgetServices       <- module
        mainBudgetAccount    <- budgetAccount(testUser, Title("Main"))
        savingsBudgetAccount <- budgetAccount(testUser, Title("Savings"))
        _                    <- pay(testUser, mainBudgetAccount, Title("GYM 1234567"), 1_000, monthly)
        suggestions          <- suggestionsOf(testUser, date(4, 10))
        recurringTransaction <- budgetServices.plans.createRecurringTransaction(
                                  testUser,
                                  accepted(suggestions.head).copy(title = Title("Sport"))
                                )
        // Imported from the bank, not recorded by the recurring transaction
        _        <- pay(testUser, mainBudgetAccount, Title("Gym 7654321"), 1_100, later)
        imported <- suggestionsOf(testUser, date(9, 10))
        _        <- budgetServices.plans
               .setRecurringTransactionActive(testUser, recurringTransaction.id, active = false)
        stopped <- suggestionsOf(testUser, date(9, 10))
        // Another amount or another account is something else
        _         <- pay(testUser, mainBudgetAccount, Title("Gym"), 1_500, later.map(_.plusDays(9)))
        _         <- pay(testUser, savingsBudgetAccount, Title("Gym"), 1_000, later)
        different <- suggestionsOf(testUser, date(9, 20))
      } yield assertTrue(
        suggestions.size == 1,
        imported.isEmpty,
        stopped.isEmpty,
        different.map(s => (s.budgetAccountId == mainBudgetAccount.id, s.amountMinor)).toSet ==
          Set((true, 1_500L), (false, 1_000L))
      )
    },
    test("a varying bill is found among other purchases of its payee, and what is charged twice each time") {
      val testUser = newUser
      val today    = date(6, 20)
      val monthly  = (1 to 6).toList.map(month => date(month, 5))
      for {
        mainBudgetAccount <- budgetAccount(testUser, Title("Main"))
        // No amount comes twice, and each is less than a quarter above another
        _ <- ZIO.foreachDiscard(monthly.zip(List(4_000L, 4_900L, 4_400L, 5_300L, 4_200L, 4_600L)))(
               (day, amount) => pay(testUser, mainBudgetAccount, Title("Power"), amount, List(day))
             )
        _           <- pay(testUser, mainBudgetAccount, Title("Power"), 40_000, List(date(2, 20)))
        _           <- pay(testUser, mainBudgetAccount, Title("Power"), 90_000, List(date(4, 11)))
        _           <- pay(testUser, mainBudgetAccount, Title("Two tickets"), 1_000, monthly ++ monthly)
        suggestions <- suggestionsOf(testUser, today)
      } yield assertTrue(
        suggestions.map(s => (s.title: String, s.amountMinor, s.frequency, s.count)).toSet ==
          Set(
            ("Power", 4_600L, Frequency.Monthly, 6),
            ("Two tickets", 1_000L, Frequency.Monthly, 12)
          )
      )
    },
    test("an accepted expense doesn't hide an income with its title, nor a much higher price") {
      val testUser = newUser
      for {
        budgetServices    <- module
        mainBudgetAccount <- budgetAccount(testUser, Title("Main"))
        _                 <- pay(testUser, mainBudgetAccount, Title("Flat"), 1_000, (1 to 4).toList.map(date(_, 5)))
        suggestions       <- suggestionsOf(testUser, date(4, 10))
        _                 <- budgetServices.plans.createRecurringTransaction(testUser, accepted(suggestions.head))
        // On the days it would have been paid
        _ <- pay(testUser, mainBudgetAccount, Title("Flat"), 1_500, (5 to 8).toList.map(date(_, 5)))
        _ <-
          ZIO.foreachDiscard((5 to 8).toList)(month =>
            budgetServices.money
              .addTransaction(
                testUser,
                income(mainBudgetAccount, 1_000, date(month, 5), Title("Flat"))
              )
          )
        suggestionsAfterwards <- suggestionsOf(testUser, date(8, 10))
      } yield assertTrue(
        suggestionsAfterwards.map(s => (s.txKind, s.amountMinor)).toSet ==
          Set((TransactionKind.Expense, 1_500L), (TransactionKind.Income, 1_000L))
      )
    },
    test("a rejection holds for amounts up to a quarter away, and for every title of the payee") {
      val today                                         = date(6, 20)
      val monthly                                       = (1 to 6).toList.map(month => date(month, 5))
      def suggestedAfterRejecting(rejectedAmount: Long) = {
        val testUser = newUser
        for {
          budgetServices    <- module
          mainBudgetAccount <- budgetAccount(testUser, Title("Main"))
          apple             <- budgetServices.money.createPayee(
                     testUser,
                     CreatePayeeRequest(Title("Apple"), None, None)
                   )
          _ <- ZIO.foreachDiscard(monthly)(day =>
                 budgetServices.money.addTransaction(
                   testUser,
                   expense(mainBudgetAccount, 1_000, day, Title("Cloud")).copy(payeeId =
                     Some(apple.id)
                   )
                 )
               )
          _ <- budgetServices.plans.rejectRecurringTransaction(
                 testUser,
                 CreateRejectedRecurringTransactionRequest(
                   mainBudgetAccount.id,
                   TransactionKind.Expense,
                   Some(apple.id),
                   Title("Other title"),
                   rejectedAmount
                 )
               )
          suggestions <- suggestionsOf(testUser, today)
        } yield suggestions.nonEmpty
      }
      for {
        // From 1000 * 4 / 5 to 1000 * 5 / 4
        suggested <- ZIO.foreach(List(799L, 800L, 1_250L, 1_251L))(suggestedAfterRejecting)
      } yield assertTrue(suggested == List(true, false, false, true))
    },
    test("refused: rejecting a transfer, nothing, or something with the payee of another user") {
      val (testUser, otherUser) = (newUser, newUser)
      for {
        budgetServices    <- module
        mainBudgetAccount <- budgetAccount(testUser, Title("Main"))
        theirPayee        <-
          budgetServices.money
            .createPayee(otherUser, CreatePayeeRequest(Title("Doctor"), None, None))
        valid = CreateRejectedRecurringTransactionRequest(
                  mainBudgetAccount.id,
                  TransactionKind.Expense,
                  None,
                  Title("Shop"),
                  100
                )
        budgetErrors <- ZIO.foreach(
                          List(
                            valid.copy(txKind = TransactionKind.Transfer),
                            valid.copy(amountMinor = 0),
                            valid.copy(payeeId = Some(theirPayee.id))
                          )
                        )(budgetServices.plans.rejectRecurringTransaction(testUser, _).flip)
        listed <- budgetServices.plans.rejectedRecurringTransactions(testUser)
      } yield assertTrue(
        budgetErrors == List(
          BudgetError.Invalid("recurring transactions record income or expenses"),
          BudgetError.Invalid("the amount must be positive"),
          BudgetError.PayeeNotFound(theirPayee.id)
        ),
        listed.isEmpty
      )
    },
    test("a suggestion accepted many times at once is made once, and not if one of its payments is gone") {
      val testUser = newUser
      val today    = date(6, 20)
      for {
        budgetServices    <- module
        mainBudgetAccount <- budgetAccount(testUser, Title("Main"))
        _                 <- pay(testUser, mainBudgetAccount, Title("Gym"), 1_000, (1 to 6).toList.map(date(_, 5)))
        pool              <-
          pay(testUser, mainBudgetAccount, Title("Pool"), 1_000, (1 to 6).toList.map(date(_, 6)))
        suggestions <- suggestionsOf(testUser, today)
        suggestionOf = (title: Title) => suggestions.find(_.title == title).get
        results     <- ZIO.foreachPar(1 to 8)(_ =>
                     budgetServices.plans
                       .createRecurringTransaction(testUser, accepted(suggestionOf(Title("Gym"))))
                       .either
                   )
        _           <- budgetServices.money.deleteTransaction(testUser, pool.head.id)
        budgetError <-
          budgetServices.plans
            .createRecurringTransaction(testUser, accepted(suggestionOf(Title("Pool"))))
            .flip
        recurringTransactionViews <- budgetServices.plans.recurringTransactions(testUser)
      } yield assertTrue(
        results.count(_.isRight) == 1,
        budgetError == BudgetError.TransactionNotFound(pool.head.id),
        recurringTransactionViews.map(_.recurringTransaction.title: String) == List("Gym")
      )
    }
  ).provideLayer(TestServices.budget) @@ TestAspect.timeout(3.minutes)

}
