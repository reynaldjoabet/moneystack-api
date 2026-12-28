package moneystack.service.budget

import java.time.{Instant, LocalDate}

import moneystack.model.budget.*
import moneystack.model.budget.MoneyApi.NewTransaction
import resourceserver.model.jose.Subject
import cats.syntax.all.*

/**
  * Builds transactions from what a user, a CSV file or a recurring transaction gives, checking it
  * against the owner's data. Pure.
  */
object TransactionDrafts {

  /**
    * What the owner has. `purchases` need only hold the transactions a new refund names, and
    * `budgets` is only needed for a request that leaves some out.
    */
  final case class OwnedEntities(
      budgetAccounts: List[BudgetAccount],
      categories: List[Category],
      payees: List[Payee],
      tags: List[Tag],
      objectives: List[Objective],
      rules: List[Rule],
      purchases: List[Transaction] = Nil,
      budgets: Set[BudgetId] = Set.empty
  ) {

    lazy val payeeOf: String => Option[Payee] = Payees.finder(payees)
    lazy val usableRules: List[Rule]          = Rules.usable(rules, categories)

  }

  /**
    * Most splits of one transaction.
    */
  val MaxSplits = 200

  private def checkTagCount(tagIds: List[TagId]): Either[BudgetError, Unit] =
    check(
      tagIds.sizeIs <= Tag.MaxPerItem,
      BudgetError.Invalid(s"at most ${Tag.MaxPerItem} tags at once")
    )

  private def check(ok: Boolean, budgetError: => BudgetError): Either[BudgetError, Unit] =
    Either.cond(ok, (), budgetError)

  private def kindOf(transactionKind: TransactionKind): CategoryKind =
    if (transactionKind == TransactionKind.Income) CategoryKind.Income else CategoryKind.Expense

  /**
    * The purchases `newTransaction` gives money back for.
    */
  def refunded(newTransaction: NewTransaction): List[TransactionId] =
    (newTransaction.refundOf.toList ++ newTransaction.splits
      .getOrElse(Nil)
      .flatMap(_.refundOf)).distinct

  /**
    * An archived category takes nothing new, but a transaction that has it (`previousCategoryIds`)
    * keeps it when edited.
    */
  def usable(
      category: Category,
      previousCategoryIds: Set[CategoryId] = Set.empty
  ): Either[BudgetError, Unit] =
    check(
      !category.archived || previousCategoryIds(category.id),
      BudgetError.Invalid(s"category ${category.name} is archived")
    )

  /**
    * Checks a request and fills in payee, category, rule effects and default tags. `old` is what an
    * edit replaces.
    */
  def transaction(
      owner: Subject,
      transactionId: TransactionId,
      newTransaction: NewTransaction,
      ownedEntities: OwnedEntities,
      now: Instant,
      old: Option[Transaction]
  ): Either[BudgetError, Transaction] = {
    val splits  = newTransaction.splits.getOrElse(Nil)
    val catKind = kindOf(newTransaction.kind)
    val before  = old.toList.flatMap(t => t.categoryId.toList ++ t.splits.map(_.categoryId)).toSet

    def category(categoryId: CategoryId, categoryKind: CategoryKind) =
      for {
        foundCategory <- ownedEntities.categories
                           .find(_.id == categoryId)
                           .toRight(BudgetError.CategoryNotFound(categoryId))
        _ <- check(
               newTransaction.kind != TransactionKind.Transfer && foundCategory.kind == categoryKind,
               BudgetError.Invalid(
                 s"category ${foundCategory.name} is for ${foundCategory.kind.key}"
               )
             )
        _ <- usable(foundCategory, before)
      } yield ()

    for {
      budgetAccount <- ownedEntities.budgetAccounts
                         .find(_.id == newTransaction.budgetAccountId)
                         .toRight(BudgetError.BudgetAccountNotFound(newTransaction.budgetAccountId))
      _ <- check(newTransaction.amountMinor > 0, BudgetError.Invalid("amount must be positive"))
      _ <- check(splits.sizeIs <= MaxSplits, BudgetError.Invalid(s"at most $MaxSplits splits"))
      _ <- (newTransaction.tags.getOrElse(Nil) :: splits.map(_.tags)).traverse_(checkTagCount)
      _ <- newTransaction.categoryId.traverse_(category(_, catKind))
      // The refund of a purchase takes money off the purchase's kind of category.
      _ <- splits.traverse_(s =>
             category(s.categoryId, if (s.refundOf.isDefined) CategoryKind.Expense else catKind)
           )
      _ <- check(
             splits.isEmpty || (splits.forall(_.amountMinor > 0) && splits
               .map(_.amountMinor)
               .sum == newTransaction.amountMinor && newTransaction.categoryId.isEmpty),
             BudgetError.Invalid(
               "splits must be positive, add up to the amount, and replace the category"
             )
           )
      _ <-
        newTransaction.payeeId.traverse_(p =>
          check(ownedEntities.payees.exists(_.id == p), BudgetError.PayeeNotFound(p))
        )
      _ <- (newTransaction.tags.getOrElse(Nil) ++ splits.flatMap(_.tags)).traverse_(t =>
             check(ownedEntities.tags.exists(_.id == t), BudgetError.TagNotFound(t))
           )
      _ <- newTransaction.objectiveId.traverse_(o =>
             check(ownedEntities.objectives.exists(_.id == o), BudgetError.ObjectiveNotFound(o))
           )
      // An edit may keep one that was deleted since. Without the check, the owner of a shared account could take spending
      // out of the budgets of the people who can see it
      kept = old.toList.flatMap(_.excludedBudgets).toSet
      _   <-
        newTransaction.excludedBudgets
          .getOrElse(Nil)
          .traverse_(g => check(ownedEntities.budgets(g) || kept(g), BudgetError.BudgetNotFound(g)))
      _ <- destination(newTransaction, budgetAccount, ownedEntities.budgetAccounts)
      _ <- check(
             newTransaction.refundOf.isEmpty || splits.forall(_.refundOf.isEmpty),
             BudgetError.Invalid("refundOf goes on the transaction or on its splits, not both")
           )
      _ <-
        refunded(newTransaction).traverse_(r =>
          check(
            newTransaction.kind == TransactionKind.Income,
            BudgetError.Invalid("a refund is income")
          ) *>
            check(
              ownedEntities.purchases.exists(t =>
                t.id == r && ownedEntities.budgetAccounts
                  .exists(_.id == t.budgetAccountId) && t.kind == TransactionKind.Expense
              ),
              BudgetError.Invalid("refundOf must be one of your expenses")
            )
        )
    } yield {
      val payeeId = newTransaction.payeeId.orElse(
        Option
          .when(newTransaction.kind != TransactionKind.Transfer)(
            ownedEntities.payeeOf(newTransaction.title).map(_.id)
          )
          .flatten
      )
      val (categoryId, categorySource) = newTransaction.categoryId
        .map(_ -> CategorySource.Manual)
        .orElse(
          Option
            .when(newTransaction.kind != TransactionKind.Transfer && splits.isEmpty)(
              payeeId
                .flatMap(p => ownedEntities.payees.find(_.id == p))
                .flatMap(defaultCategory(_, catKind, ownedEntities.categories))
                .map(_ -> CategorySource.Payee)
            )
            .flatten
        )
        .fold[(Option[CategoryId], CategorySource)]((None, CategorySource.Unset))((c, s) =>
          (Some(c), s)
        )
      val transaction = Transaction(
        transactionId,
        owner,
        newTransaction.budgetAccountId,
        newTransaction.kind,
        newTransaction.amountMinor,
        newTransaction.date,
        newTransaction.title,
        newTransaction.note,
        categoryId,
        categorySource,
        payeeId,
        newTransaction.tags.getOrElse(Nil).distinct,
        splits.map(s => s.copy(tags = s.tags.distinct)),
        newTransaction.toBudgetAccountId,
        newTransaction.toAmountMinor.orElse(
          Option.when(newTransaction.kind == TransactionKind.Transfer)(newTransaction.amountMinor)
        ),
        newTransaction.refundOf,
        newTransaction.objectiveId,
        old.flatMap(_.recurringTransactionId),
        old.flatMap(_.dueDate),
        newTransaction.excludedBudgets.getOrElse(Nil).distinct,
        old.flatMap(_.importKey),
        owner,
        old.fold(now)(_.createdAt),
        // The other side's key stays only while the money still goes to that account.
        toImportKey =
          old.filter(_.toBudgetAccountId == newTransaction.toBudgetAccountId).flatMap(_.toImportKey)
      )
      val ruled = Rules.run(ownedEntities.usableRules, transaction)._1
      // As with categories, what the author chose beats a rule. Left out, an edit keeps an earlier exclusion.
      val counted = ruled.copy(excludeFromStats =
        newTransaction.excludeFromStats.getOrElse(
          old.exists(_.excludeFromStats) || ruled.excludeFromStats
        )
      )
      // An edit says which tags stay, so only a new transaction that names none gets the defaults.
      if (old.isEmpty && newTransaction.tags.isEmpty)
        withDefaultTags(counted, ownedEntities.categories)
      else counted
    }
  }

  private def destination(
      newTransaction: NewTransaction,
      budgetAccount: BudgetAccount,
      budgetAccounts: List[BudgetAccount]
  ): Either[BudgetError, Unit] =
    newTransaction.kind match {
      case TransactionKind.Transfer =>
        for {
          toId <-
            newTransaction.toBudgetAccountId.toRight(
              BudgetError.Invalid("a transfer needs toBudgetAccountId")
            )
          toBudgetAccount <-
            budgetAccounts.find(_.id == toId).toRight(BudgetError.BudgetAccountNotFound(toId))
          _ <-
            check(
              toBudgetAccount.id != budgetAccount.id,
              BudgetError.Invalid("a transfer needs two different accounts")
            )
          _ <- check(
                 toBudgetAccount.currency == budgetAccount.currency || newTransaction.toAmountMinor
                   .exists(_ > 0),
                 BudgetError.Invalid("a transfer between currencies needs toAmountMinor")
               )
        } yield ()
      case TransactionKind.Income | TransactionKind.Expense =>
        check(
          newTransaction.toBudgetAccountId.isEmpty && newTransaction.toAmountMinor.isEmpty,
          BudgetError.Invalid("only transfers have a destination account")
        )
    }

  /**
    * The payee's default category, if it fits `categoryKind` and isn't archived.
    */
  private def defaultCategory(
      payee: Payee,
      categoryKind: CategoryKind,
      categories: List[Category]
  ): Option[CategoryId] =
    payee.defaultCategoryId.filter(c =>
      categories.exists(x => x.id == c && x.kind == categoryKind && !x.archived)
    )

  /**
    * Adds the default tags of `transaction`'s category, and to each split without tags those of its
    * own.
    */
  def withDefaultTags(transaction: Transaction, categories: List[Category]): Transaction = {
    def of(categoryId: CategoryId) = categories.find(_.id == categoryId).fold(Nil)(_.defaultTags)
    transaction.copy(
      tags = Tag.added(transaction.tags, transaction.categoryId.toList.flatMap(of)),
      splits =
        transaction.splits.map(s => if (s.tags.isEmpty) s.copy(tags = of(s.categoryId)) else s)
    )
  }

  /**
    * The rows of a CSV file as transactions of `account`, waiting for review. A category the file
    * names is used even when archived: the file says what the past was.
    */
  def imported(
      owner: Subject,
      budgetAccount: BudgetAccount,
      rows: List[(TransactionId, StatementRow)],
      ownedEntities: OwnedEntities,
      now: Instant
  ): List[Transaction] =
    Rules
      .runAll(
        ownedEntities.usableRules,
        rows.map((id, row) => fromRow(owner, id, budgetAccount, row, ownedEntities, now))
      )
      .map(withDefaultTags(_, ownedEntities.categories))

  private def fromRow(
      owner: Subject,
      transactionId: TransactionId,
      budgetAccount: BudgetAccount,
      statementRow: StatementRow,
      ownedEntities: OwnedEntities,
      now: Instant
  ): Transaction = {
    val categoryKind = kindOf(statementRow.kind)
    val named        = statementRow.category
      .flatMap(n =>
        ownedEntities.categories.find(c => c.name.equalsIgnoreCase(n) && c.kind == categoryKind)
      )
      .map(_.id)
    val payee = statementRow.payee
      .flatMap(n => ownedEntities.payees.find(p => p.name.equalsIgnoreCase(n)))
      .orElse(ownedEntities.payeeOf(statementRow.title))
    val fromPayee = payee.flatMap(defaultCategory(_, categoryKind, ownedEntities.categories))
    Transaction(
      transactionId,
      owner,
      budgetAccount.id,
      statementRow.kind,
      statementRow.amountMinor,
      statementRow.date,
      statementRow.title,
      statementRow.note,
      named.orElse(fromPayee),
      if (named.isDefined) CategorySource.Manual
      else if (fromPayee.isDefined) CategorySource.Payee
      else CategorySource.Unset,
      payee.map(_.id),
      Nil,
      Nil,
      None,
      None,
      None,
      None,
      None,
      None,
      Nil,
      Some(statementRow.key(budgetAccount.id)),
      owner,
      now,
      needsReview = true
    )
  }

  /**
    * The next occurrence of `recurringTransaction` as a transaction, with the date the recurring
    * transaction gives it; `None` when it has ended. `auto` marks a payment nobody confirmed, which
    * waits for review.
    */
  def payment(
      recurringTransaction: RecurringTransaction,
      transactionId: TransactionId,
      on: Option[LocalDate],
      amountMinor: Option[Long],
      categories: List[Category],
      auto: Boolean,
      now: Instant
  ): Option[(LocalDate, Transaction)] =
    (
      Periods.nextDue(recurringTransaction),
      Periods.scheduled(recurringTransaction, recurringTransaction.nextIndex)
    ).mapN { (due, scheduled) =>
      val transaction = Transaction(
        transactionId,
        recurringTransaction.ownerId,
        recurringTransaction.budgetAccountId,
        recurringTransaction.txKind,
        amountMinor.getOrElse(recurringTransaction.amountMinor),
        on.getOrElse(due),
        recurringTransaction.title,
        recurringTransaction.note,
        recurringTransaction.categoryId,
        if (recurringTransaction.categoryId.isDefined) CategorySource.Recurring
        else CategorySource.Unset,
        recurringTransaction.payeeId,
        Nil,
        Nil,
        None,
        None,
        None,
        None,
        Some(recurringTransaction.id),
        Some(scheduled),
        Nil,
        None,
        recurringTransaction.ownerId,
        now,
        needsReview = auto
      )
      (scheduled, withDefaultTags(transaction, categories))
    }

}
