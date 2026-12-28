package moneystack.service.budget

import java.time.{Instant, LocalDate}

import moneystack.model.budget.*
import moneystack.model.budget.MoneyApi.NewTransaction
import resourceserver.model.jose.Subject
import cats.syntax.all.*

/**
  * Builds transactions from what a user, a CSV file or a schedule gives, checking it against the
  * owner's data. Pure.
  */
object Drafts {

  /**
    * What the owner has. `purchases` need only hold the transactions a new refund names, and
    * `budgets` is only needed for a request that leaves some out.
    */
  final case class Owned(
      wallets: List[Wallet],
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

  private def fewTags(tagIds: List[TagId]): Either[BudgetError, Unit] =
    check(
      tagIds.sizeIs <= Tag.MaxPerItem,
      BudgetError.Invalid(s"at most ${Tag.MaxPerItem} tags at once")
    )

  private def check(ok: Boolean, budgetError: => BudgetError): Either[BudgetError, Unit] =
    Either.cond(ok, (), budgetError)

  private def kindOf(txKind: TxKind): CategoryKind =
    if (txKind == TxKind.Income) CategoryKind.Income else CategoryKind.Expense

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
      has: Owned,
      now: Instant,
      old: Option[Transaction]
  ): Either[BudgetError, Transaction] = {
    val splits  = newTransaction.splits.getOrElse(Nil)
    val catKind = kindOf(newTransaction.kind)
    val before  = old.toList.flatMap(t => t.categoryId.toList ++ t.splits.map(_.categoryId)).toSet

    def category(cid: CategoryId, categoryKind: CategoryKind) =
      for {
        foundCategory <- has.categories.find(_.id == cid).toRight(BudgetError.CategoryNotFound(cid))
        _             <- check(
               newTransaction.kind != TxKind.Transfer && foundCategory.kind == categoryKind,
               BudgetError.Invalid(
                 s"category ${foundCategory.name} is for ${foundCategory.kind.key}"
               )
             )
        _ <- usable(foundCategory, before)
      } yield ()

    for {
      wallet <- has.wallets
                  .find(_.id == newTransaction.walletId)
                  .toRight(BudgetError.WalletNotFound(newTransaction.walletId))
      _ <- check(newTransaction.amountMinor > 0, BudgetError.Invalid("amount must be positive"))
      _ <- check(splits.sizeIs <= MaxSplits, BudgetError.Invalid(s"at most $MaxSplits splits"))
      _ <- (newTransaction.tags.getOrElse(Nil) :: splits.map(_.tags)).traverse_(fewTags)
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
          check(has.payees.exists(_.id == p), BudgetError.PayeeNotFound(p))
        )
      _ <- (newTransaction.tags.getOrElse(Nil) ++ splits.flatMap(_.tags)).traverse_(t =>
             check(has.tags.exists(_.id == t), BudgetError.TagNotFound(t))
           )
      _ <- newTransaction.objectiveId.traverse_(o =>
             check(has.objectives.exists(_.id == o), BudgetError.ObjectiveNotFound(o))
           )
      // An edit may keep one that was deleted since. Without the check, the owner of a shared wallet could take spending
      // out of the budgets of the people who can see it
      kept = old.toList.flatMap(_.excludedBudgets).toSet
      _   <- newTransaction.excludedBudgets
             .getOrElse(Nil)
             .traverse_(g => check(has.budgets(g) || kept(g), BudgetError.BudgetNotFound(g)))
      _ <- destination(newTransaction, wallet, has.wallets)
      _ <- check(
             newTransaction.refundOf.isEmpty || splits.forall(_.refundOf.isEmpty),
             BudgetError.Invalid("refundOf goes on the transaction or on its splits, not both")
           )
      _ <-
        refunded(newTransaction).traverse_(r =>
          check(newTransaction.kind == TxKind.Income, BudgetError.Invalid("a refund is income")) *>
            check(
              has.purchases.exists(t =>
                t.id == r && has.wallets.exists(_.id == t.walletId) && t.kind == TxKind.Expense
              ),
              BudgetError.Invalid("refundOf must be one of your expenses")
            )
        )
    } yield {
      val payeeId = newTransaction.payeeId.orElse(
        Option
          .when(newTransaction.kind != TxKind.Transfer)(has.payeeOf(newTransaction.title).map(_.id))
          .flatten
      )
      val (categoryId, categorySource) = newTransaction.categoryId
        .map(_ -> CategorySource.Manual)
        .orElse(
          Option
            .when(newTransaction.kind != TxKind.Transfer && splits.isEmpty)(
              payeeId
                .flatMap(p => has.payees.find(_.id == p))
                .flatMap(defaultCategory(_, catKind, has.categories))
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
        newTransaction.walletId,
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
        newTransaction.toWalletId,
        newTransaction.toAmountMinor.orElse(
          Option.when(newTransaction.kind == TxKind.Transfer)(newTransaction.amountMinor)
        ),
        newTransaction.refundOf,
        newTransaction.objectiveId,
        old.flatMap(_.scheduleId),
        old.flatMap(_.dueDate),
        newTransaction.excludedBudgets.getOrElse(Nil).distinct,
        old.flatMap(_.importKey),
        owner,
        old.fold(now)(_.createdAt),
        // The other side's key stays only while the money still goes to that wallet.
        toImportKey = old.filter(_.toWalletId == newTransaction.toWalletId).flatMap(_.toImportKey)
      )
      val ruled = Rules.run(has.usableRules, transaction)._1
      // As with categories, what the author chose beats a rule. Left out, an edit keeps an earlier exclusion.
      val counted = ruled.copy(excludeFromStats =
        newTransaction.excludeFromStats.getOrElse(
          old.exists(_.excludeFromStats) || ruled.excludeFromStats
        )
      )
      // An edit says which tags stay, so only a new transaction that names none gets the defaults.
      if (old.isEmpty && newTransaction.tags.isEmpty) withDefaultTags(counted, has.categories)
      else counted
    }
  }

  private def destination(
      newTransaction: NewTransaction,
      wallet: Wallet,
      wallets: List[Wallet]
  ): Either[BudgetError, Unit] =
    newTransaction.kind match {
      case TxKind.Transfer =>
        for {
          toId <-
            newTransaction.toWalletId.toRight(BudgetError.Invalid("a transfer needs toWalletId"))
          toWallet <- wallets.find(_.id == toId).toRight(BudgetError.WalletNotFound(toId))
          _        <-
            check(
              toWallet.id != wallet.id,
              BudgetError.Invalid("a transfer needs two different wallets")
            )
          _ <- check(
                 toWallet.currency == wallet.currency || newTransaction.toAmountMinor.exists(_ > 0),
                 BudgetError.Invalid("a transfer between currencies needs toAmountMinor")
               )
        } yield ()
      case TxKind.Income | TxKind.Expense =>
        check(
          newTransaction.toWalletId.isEmpty && newTransaction.toAmountMinor.isEmpty,
          BudgetError.Invalid("only transfers have a destination wallet")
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
    * The rows of a CSV file as transactions of `wallet`, waiting for review. A category the file
    * names is used even when archived: the file says what the past was.
    */
  def imported(
      owner: Subject,
      wallet: Wallet,
      rows: List[(TransactionId, CsvRow)],
      has: Owned,
      now: Instant
  ): List[Transaction] =
    Rules
      .runAll(has.usableRules, rows.map((id, row) => fromRow(owner, id, wallet, row, has, now)))
      .map(withDefaultTags(_, has.categories))

  private def fromRow(
      owner: Subject,
      transactionId: TransactionId,
      wallet: Wallet,
      csvRow: CsvRow,
      has: Owned,
      now: Instant
  ): Transaction = {
    val categoryKind = kindOf(csvRow.kind)
    val named        = csvRow.category
      .flatMap(n => has.categories.find(c => c.name.equalsIgnoreCase(n) && c.kind == categoryKind))
      .map(_.id)
    val payee = csvRow.payee
      .flatMap(n => has.payees.find(p => p.name.equalsIgnoreCase(n)))
      .orElse(has.payeeOf(csvRow.title))
    val fromPayee = payee.flatMap(defaultCategory(_, categoryKind, has.categories))
    Transaction(
      transactionId,
      owner,
      wallet.id,
      csvRow.kind,
      csvRow.amountMinor,
      csvRow.date,
      csvRow.title,
      csvRow.note,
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
      Some(csvRow.key(wallet.id)),
      owner,
      now,
      needsReview = true
    )
  }

  /**
    * The next occurrence of `schedule` as a transaction, with the date the schedule gives it;
    * `None` when it has ended. `auto` marks a payment nobody confirmed, which waits for review.
    */
  def payment(
      schedule: Schedule,
      transactionId: TransactionId,
      on: Option[LocalDate],
      amountMinor: Option[Long],
      categories: List[Category],
      auto: Boolean,
      now: Instant
  ): Option[(LocalDate, Transaction)] =
    (Periods.nextDue(schedule), Periods.scheduled(schedule, schedule.nextIndex)).mapN {
      (due, scheduled) =>
        val transaction = Transaction(
          transactionId,
          schedule.ownerId,
          schedule.walletId,
          schedule.txKind,
          amountMinor.getOrElse(schedule.amountMinor),
          on.getOrElse(due),
          schedule.title,
          schedule.note,
          schedule.categoryId,
          if (schedule.categoryId.isDefined) CategorySource.Schedule else CategorySource.Unset,
          schedule.payeeId,
          Nil,
          Nil,
          None,
          None,
          None,
          None,
          Some(schedule.id),
          Some(scheduled),
          Nil,
          None,
          schedule.ownerId,
          now,
          needsReview = auto
        )
        (scheduled, withDefaultTags(transaction, categories))
    }

}
