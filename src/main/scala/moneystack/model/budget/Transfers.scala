package moneystack.model.budget

import java.time.temporal.ChronoUnit
import java.time.LocalDate

import moneystack.model.money.FxTable

/**
  * An expense and an income that look like the two sides of one transfer; `score` is 0 to 100.
  */
final case class TransferMatch(expense: Transaction, income: Transaction, score: Int)

/**
  * Why a transaction can't become a transfer; `key` names the reason in responses.
  */
enum NotATransfer(val key: String) derives CanEqual {

  case NotFound          extends NotATransfer("not_found")
  case AlreadyTransfer   extends NotATransfer("already_transfer")
  case SameBudgetAccount extends NotATransfer("same_account")

  /**
    * Only for a bulk change: nobody has said what arrives in the other currency.
    */
  case OtherCurrency extends NotATransfer("other_currency")
  case HasSplits     extends NotATransfer("has_splits")

  /**
    * It is a refund, or a purchase with one.
    */
  case Refund extends NotATransfer("refund")

  /**
    * It pays a recurring transaction or counts toward an objective, which a transfer would lose.
    */
  case Linked extends NotATransfer("linked")

}

/**
  * Turning income and expenses that only move money between one's own accounts into transfers.
  */
object Transfers {

  /**
    * How many days the two sides may be apart.
    */
  val MaxDaysApart = 5

  /**
    * Between currencies, how far the received amount may be from the sent one at the day's rate, in
    * percent.
    */
  val MaxRateGapPct = 3

  // Of n expenses and m incomes with the same amount on the same day, all n * m are possible transfers. A CSV file can
  // have thousands of each, whose pairs would fill the memory of the server

  /**
    * Most pairs that are compared, the newest first.
    */
  private[budget] val MaxCompared = 1_000_000

  /**
    * Most pairs that are kept to choose the best from.
    */
  private[budget] val MaxKept = 100_000

  /**
    * What keeps `transaction` from becoming one side of a transfer; `refunded` are the purchases
    * that have a refund.
    */
  private def blocked(
      transaction: Transaction,
      refunded: Set[TransactionId]
  ): Option[NotATransfer] =
    if (transaction.kind == TransactionKind.Transfer) Some(NotATransfer.AlreadyTransfer)
    else if (transaction.refunded.nonEmpty || refunded(transaction.id)) Some(NotATransfer.Refund)
    else if (transaction.splits.nonEmpty) Some(NotATransfer.HasSplits)
    else if (transaction.recurringTransactionId.isDefined || transaction.objectiveId.isDefined)
      Some(NotATransfer.Linked)
    else None

  private def uncategorised(transaction: Transaction): Transaction =
    transaction.copy(
      kind = TransactionKind.Transfer,
      categoryId = None,
      categorySource = CategorySource.Unset,
      payeeId = None,
      needsReview = false
    )

  /**
    * `transaction` as a transfer between its account and `otherBudgetAccount`: to
    * `otherBudgetAccount` if it was an expense, from it if it was income.
    */
  def withBudgetAccount(
      transaction: Transaction,
      otherBudgetAccount: BudgetAccount,
      budgetAccounts: Map[BudgetAccountId, BudgetAccount],
      refunded: Set[TransactionId]
  ): Either[NotATransfer, Transaction] =
    budgetAccounts.get(transaction.budgetAccountId).toRight(NotATransfer.NotFound).flatMap {
      ownBudgetAccount =>
        blocked(transaction, refunded) match {
          case Some(reason)                                         => Left(reason)
          case None if ownBudgetAccount.id == otherBudgetAccount.id =>
            Left(NotATransfer.SameBudgetAccount)
          case None if ownBudgetAccount.currency != otherBudgetAccount.currency =>
            Left(NotATransfer.OtherCurrency)
          case None if transaction.kind == TransactionKind.Income =>
            Right(
              uncategorised(transaction).copy(
                budgetAccountId = otherBudgetAccount.id,
                toBudgetAccountId = Some(ownBudgetAccount.id),
                toAmountMinor = Some(transaction.amountMinor),
                // The key belongs to the account it was imported into, which is now the receiving one.
                importKey = None,
                toImportKey = transaction.importKey
              )
            )
          case None =>
            Right(
              uncategorised(transaction)
                .copy(
                  toBudgetAccountId = Some(otherBudgetAccount.id),
                  toAmountMinor = Some(transaction.amountMinor)
                )
            )
        }
    }

  /**
    * The transfer that `expense` and `income` make together, keeping the expense's id, date and
    * title.
    */
  def merge(
      expense: Transaction,
      income: Transaction,
      refunded: Set[TransactionId]
  ): Either[NotATransfer, Transaction] =
    blocked(expense, refunded)
      .orElse(blocked(income, refunded))
      .orElse(
        Option.when(expense.budgetAccountId == income.budgetAccountId)(
          NotATransfer.SameBudgetAccount
        )
      )
      .orElse(
        Option.when(
          expense.kind != TransactionKind.Expense || income.kind != TransactionKind.Income
        )(
          NotATransfer.NotFound
        )
      )
      .toLeft(
        uncategorised(expense).copy(
          note = expense.note.orElse(income.note),
          tags = (expense.tags ++ income.tags).distinct,
          toBudgetAccountId = Some(income.budgetAccountId),
          toAmountMinor = Some(income.amountMinor),
          excludeFromStats = expense.excludeFromStats || income.excludeFromStats,
          toImportKey = income.importKey
        )
      )

  /**
    * 100 for the same amount, currency and day; 6 less for each day apart. Between currencies 10
    * less, and 5 less for each percent the amounts differ at the day's rate. `None` when they are
    * too far apart to be one transfer.
    */
  private def score(
      expense: Transaction,
      income: Transaction,
      budgetAccounts: Map[BudgetAccountId, BudgetAccount],
      fxTable: FxTable
  ): Option[Int] = {
    val days = ChronoUnit.DAYS.between(expense.date, income.date).abs
    for {
      fromBudgetAccount <- budgetAccounts.get(expense.budgetAccountId)
      toBudgetAccount   <- budgetAccounts.get(income.budgetAccountId)
      if fromBudgetAccount.id != toBudgetAccount.id && days <= MaxDaysApart
      lost <-
        if (fromBudgetAccount.currency == toBudgetAccount.currency)
          Option.when(expense.amountMinor == income.amountMinor)(BigDecimal(0))
        else
          Reports
            .convert(
              fxTable,
              expense.amountMinor,
              fromBudgetAccount.currency,
              toBudgetAccount.currency,
              expense.date
            )
            .toOption
            .filter(_ > 0)
            .map(sent => BigDecimal((income.amountMinor - sent).abs) * 100 / sent)
            .filter(_ <= MaxRateGapPct)
            .map(gap => gap * 5 + 10)
    } yield (BigDecimal(100) - days * 6 - lost).setScale(0, BigDecimal.RoundingMode.HALF_EVEN).toInt
  }

  /**
    * The likely transfers among `transactions`, best first, each transaction in at most one;
    * `rejected` pairs are left out.
    */
  def suggest(
      transactions: List[Transaction],
      budgetAccounts: Map[BudgetAccountId, BudgetAccount],
      fxTable: FxTable,
      refunded: Set[TransactionId],
      rejected: Set[(TransactionId, TransactionId)],
      minScore: Int
  ): List[TransferMatch] = {
    val openTransactions                           = transactions.filter(blocked(_, refunded).isEmpty)
    val incomes: Map[LocalDate, List[Transaction]] =
      openTransactions.filter(_.kind == TransactionKind.Income).groupBy(_.date)
    val compared = for {
      expense <-
        openTransactions.filter(_.kind == TransactionKind.Expense).sortBy(_.date).reverseIterator
      days   <- (-MaxDaysApart to MaxDaysApart).iterator
      income <- incomes.getOrElse(expense.date.plusDays(days.toLong), Nil).iterator
    } yield (expense, income)
    val pairs = compared
      .take(MaxCompared)
      .filterNot((expense, income) => rejected((expense.id, income.id)))
      .flatMap((expense, income) =>
        score(expense, income, budgetAccounts, fxTable)
          .filter(_ >= minScore)
          .map(TransferMatch(expense, income, _))
      )
      .take(MaxKept)
      .toList
    // The id breaks ties, so that the same data always gives the same pairs.
    pairs
      .sortBy(m => (-m.score, m.expense.date, m.expense.id.value, m.income.id.value))
      .foldLeft((List.empty[TransferMatch], Set.empty[TransactionId])) {
        case ((keptTransferMatches, usedTransactionIds), m) =>
          if (usedTransactionIds(m.expense.id) || usedTransactionIds(m.income.id))
            (keptTransferMatches, usedTransactionIds)
          else (m :: keptTransferMatches, usedTransactionIds + m.expense.id + m.income.id)
      }
      ._1
      .reverse
  }

}
