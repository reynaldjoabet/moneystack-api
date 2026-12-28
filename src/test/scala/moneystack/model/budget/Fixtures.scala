package moneystack.model.budget

import java.time.{Instant, LocalDate}
import java.util.UUID

import moneystack.model.money.CurrencyCode
import moneystack.model.text.Title
import moneystack.model.Frequency
import resourceserver.model.jose.Subject

/**
  * Builders for the domain tests.
  */
object Fixtures {

  val owner: Subject                                          = Subject.assume(UUID.randomUUID().toString)
  def date(month: Int, day: Int, year: Int = 2026): LocalDate = LocalDate.of(year, month, day)

  def budgetAccount(
      currency: CurrencyCode = CurrencyCode.USD,
      opening: Long = 0L,
      budgetAccountKind: BudgetAccountKind = BudgetAccountKind.Checking
  ): BudgetAccount =
    BudgetAccount(
      BudgetAccountId.assume(UUID.randomUUID()),
      owner,
      Title("Account"),
      budgetAccountKind,
      currency,
      opening,
      archived = false,
      Instant.EPOCH
    )

  def category(
      name: String,
      categoryKind: CategoryKind = CategoryKind.Expense,
      parentCategory: Option[Category] = None
  ): Category =
    Category(
      CategoryId.assume(UUID.randomUUID()),
      owner,
      Title.assume(name),
      categoryKind,
      parentCategory.map(_.id),
      None,
      archived = false
    )

  def transaction(
      budgetAccount: BudgetAccount,
      transactionKind: TransactionKind,
      amount: Long,
      date: LocalDate,
      category: Option[Category] = None,
      title: String = "tx",
      splits: List[Split] = Nil,
      toBudgetAccount: Option[BudgetAccount] = None,
      toAmount: Option[Long] = None,
      refundOf: Option[Transaction] = None,
      objectiveId: Option[ObjectiveId] = None
  ): Transaction =
    Transaction(
      TransactionId.assume(UUID.randomUUID()),
      owner,
      budgetAccount.id,
      transactionKind,
      amount,
      date,
      Title.assume(title),
      None,
      category.map(_.id),
      if (category.isDefined) CategorySource.Manual else CategorySource.Unset,
      None,
      Nil,
      splits,
      toBudgetAccount.map(_.id),
      toAmount,
      refundOf.map(_.id),
      objectiveId,
      None,
      None,
      Nil,
      None,
      owner,
      Instant.EPOCH
    )

  def budget(
      recurrence: Recurrence,
      start: LocalDate,
      amount: Long = 1000L,
      length: Int = 1,
      end: Option[LocalDate] = None
  ): Budget =
    Budget(
      BudgetId.assume(UUID.randomUUID()),
      owner,
      Title("Budget"),
      amount,
      CurrencyCode.USD,
      recurrence,
      length,
      start,
      end,
      Nil,
      Nil,
      Nil,
      income = false,
      rollover = false,
      Nil,
      pinned = false,
      archived = false,
      Instant.EPOCH
    )

  def recurringTransaction(
      frequency: Frequency,
      start: LocalDate,
      interval: Int = 1,
      max: Option[Int] = None,
      end: Option[LocalDate] = None
  ): RecurringTransaction =
    RecurringTransaction(
      RecurringTransactionId.assume(UUID.randomUUID()),
      owner,
      RecurringTransactionKind.Subscription,
      Title("Netflix"),
      BudgetAccountId.assume(UUID.randomUUID()),
      TransactionKind.Expense,
      1599L,
      None,
      None,
      None,
      frequency,
      interval,
      start,
      end,
      max,
      autoPay = false,
      3,
      0,
      active = true,
      Instant.EPOCH
    )

}
