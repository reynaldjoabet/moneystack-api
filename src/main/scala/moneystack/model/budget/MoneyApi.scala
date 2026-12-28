package moneystack.model.budget

import java.time.{Instant, LocalDate}

import moneystack.model.money.CurrencyCode
import moneystack.model.text.{FreeText, Title}
import moneystack.model.usage.StorageUnits

/**
  * The request and response shapes of the money routes (accounts, catalogue, transactions, rules,
  * CSV).
  */
object MoneyApi {

  final case class BudgetAccountView(budgetAccount: BudgetAccount, shared: Boolean)

  final case class NewBudgetAccount(
      name: Title,
      kind: BudgetAccountKind,
      currency: CurrencyCode,
      openingBalanceMinor: Option[Long]
  )

  /**
    * How many transactions changed, and how many transfers between two merged accounts are gone.
    */
  final case class MergeReport(transactions: Int, deletedTransfers: Int)

  final case class NewTransactionTemplate(
      name: Title,
      budgetAccountId: BudgetAccountId,
      kind: TransactionKind,
      amountMinor: Option[Long],
      title: Title,
      note: Option[FreeText],
      categoryId: Option[CategoryId],
      payeeId: Option[PayeeId],
      tags: Option[List[TagId]],
      toBudgetAccountId: Option[BudgetAccountId]
  )

  /**
    * What is different this time. `toAmountMinor` is needed for transfers between currencies.
    */
  final case class TemplateUse(
      date: Option[LocalDate],
      amountMinor: Option[Long],
      toAmountMinor: Option[Long]
  )

  final case class NewCategory(
      name: Title,
      kind: CategoryKind,
      parentId: Option[CategoryId],
      colour: Option[String],
      defaultTags: Option[List[TagId]] = None
  )

  final case class NewPayee(
      name: Title,
      aliases: Option[List[String]],
      defaultCategoryId: Option[CategoryId]
  )

  final case class NewRule(
      name: Title,
      position: Option[Int],
      matchAll: Option[Boolean],
      conditions: List[RuleCondition],
      actions: List[Action]
  )

  /**
    * Without `categoryId` an expense or income is categorised by its payee's default, then by
    * rules. `toAmountMinor` is needed for transfers between currencies. A new transaction without
    * `tags` starts with its category's default tags. To refund several purchases at once, split the
    * income and give each split the purchase it refunds.
    */
  final case class NewTransaction(
      budgetAccountId: BudgetAccountId,
      kind: TransactionKind,
      amountMinor: Long,
      date: LocalDate,
      title: Title,
      note: Option[FreeText],
      categoryId: Option[CategoryId],
      payeeId: Option[PayeeId],
      tags: Option[List[TagId]],
      splits: Option[List[Split]],
      toBudgetAccountId: Option[BudgetAccountId],
      toAmountMinor: Option[Long],
      refundOf: Option[TransactionId],
      objectiveId: Option[ObjectiveId],
      excludedBudgets: Option[List[BudgetId]],
      /**
        * Left out of reports and budgets. On an update, left as it was when absent.
        */
      excludeFromStats: Option[Boolean] = None
  )

  /**
    * How many transactions one bulk change may touch.
    */
  val MaxBulk = 1000

  /**
    * How many pairs may be linked or rejected at once.
    */
  val MaxPairs = 200

  /**
    * The most that one CSV export may hold. The accounts that others share count too, so without it
    * someone with many accounts could have the server load more than its memory holds. It is as
    * much as one user can store by default, so one's own transactions fit.
    */
  val MaxExport: StorageUnits = StorageUnits(25000L)

  /**
    * `search` finds text in the title or note, or an exact amount (`12.50`, `$1,234.56`).
    * `minAmountMinor` and `maxAmountMinor` are compared in `currency`, or in each account's own
    * when it is absent. A transaction needs one of `tags`, if there are any, and none of
    * `excludedTags`; tags on its splits count.
    */
  final case class Filter(
      budgetAccount: Option[BudgetAccountId],
      category: Option[CategoryId],
      search: Option[String],
      from: LocalDate,
      to: LocalDate,
      limit: Int,
      tags: List[TagId] = Nil,
      excludedTags: List[TagId] = Nil,
      minAmountMinor: Option[Long] = None,
      maxAmountMinor: Option[Long] = None,
      currency: Option[CurrencyCode] = None
  )

  final case class DefaultTags(category: Category, updated: Int)

  /**
    * A transaction nobody has looked at yet, and what is worth checking about it.
    */
  final case class ReviewItem(
      transaction: Transaction,
      missingCategory: Boolean,
      transfer: Option[TransferMatch]
  )

  /**
    * `waiting` counts everything that waits for review, also what `items` leaves out.
    */
  final case class Review(waiting: Int, items: List[ReviewItem])

  final case class TransferPair(expenseId: TransactionId, incomeId: TransactionId)

  /**
    * A pair its owner said is not one transfer.
    */
  final case class RejectedTransfer(expense: Transaction, income: Transaction, rejectedAt: Instant)

  /**
    * The most rejected pairs listed, and taken into account when suggesting.
    */
  val MaxRejectedListed = 500
  val MaxRejectedKept   = 10000

  /**
    * `skipped` counts the pairs that can't be one transfer, or no longer can.
    */
  final case class LinkedTransfers(linked: Int, skipped: Int)

  /**
    * What a bulk change to transfers did, or with `applied` false would do; `skipped` counts the
    * rest by reason.
    */
  final case class BulkTransfer(converted: Int, skipped: Map[String, Int], applied: Boolean)

  final case class RuleRun(
      matched: Int,
      changed: Int,
      applied: Boolean,
      transactions: List[Transaction]
  )

  /**
    * `importId` names the import in the history, to undo it; a dry run, or one that added nothing,
    * has none.
    */
  final case class TransactionImportReport(
      rows: Int,
      imported: Int,
      duplicates: Int,
      createdCategories: List[String],
      errors: List[String],
      importId: Option[ImportId] = None
  )

  /**
    * Starter categories, after Cashew's and Expense Manager's defaults.
    */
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

}
