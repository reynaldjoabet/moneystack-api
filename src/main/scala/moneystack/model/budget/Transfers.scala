package moneystack.model.budget

import java.time.temporal.ChronoUnit
import java.time.LocalDate

import moneystack.model.money.{CurrencyCode, FxTable}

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
    * that have a refund. `TransactionRepository.transferCandidates` has the same rules in SQL.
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
      expense: TransferCandidate,
      income: TransferCandidate,
      budgetAccounts: Map[BudgetAccountId, BudgetAccount],
      sentMinorIn: Map[CurrencyCode, Long]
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
          sentMinorIn
            .get(toBudgetAccount.currency)
            .filter(sentMinor => mayBeClose(sentMinor, income.amountMinor))
            .map(sentMinor => BigDecimal((income.amountMinor - sentMinor).abs) * 100 / sentMinor)
            .filter(_ <= MaxRateGapPct)
            .map(gap => gap * 5 + 10)
    } yield (BigDecimal(100) - days * 6 - lost).setScale(0, BigDecimal.RoundingMode.HALF_EVEN).toInt
  }

  /**
    * False for nearly all pairs that are too far apart, without the slow exact calculation. It lets
    * through a little more than [[MaxRateGapPct]], so that its own rounding never decides.
    */
  private def mayBeClose(sentMinor: Long, receivedMinor: Long): Boolean =
    (receivedMinor.toDouble - sentMinor.toDouble).abs * 100 <= sentMinor.toDouble * (MaxRateGapPct + 1)

  /**
    * What `expense` sent, in each of `currencies` that has a rate, at the rate of its day.
    */
  private def sentMinor(
      expense: TransferCandidate,
      currencies: List[CurrencyCode],
      budgetAccounts: Map[BudgetAccountId, BudgetAccount],
      fxTable: FxTable
  ): Map[CurrencyCode, Long] =
    (for {
      fromBudgetAccount <- budgetAccounts.get(expense.budgetAccountId).toList
      currency          <- currencies
      if currency != fromBudgetAccount.currency
      amountMinor <- Reports
                       .convert(
                         fxTable,
                         expense.amountMinor,
                         fromBudgetAccount.currency,
                         currency,
                         expense.date
                       )
                       .toOption
      if amountMinor > 0
    } yield currency -> amountMinor).toMap

  /**
    * The likely transfers among `transferCandidates`, best first, each of them in at most one;
    * `rejected` pairs are left out.
    */
  def suggest(
      transferCandidates: List[TransferCandidate],
      budgetAccounts: Map[BudgetAccountId, BudgetAccount],
      fxTable: FxTable,
      rejected: Set[(TransactionId, TransactionId)],
      minScore: Int
  ): List[TransferSuggestion] = {
    val incomes: Map[LocalDate, List[TransferCandidate]] =
      transferCandidates.filter(_.kind == TransactionKind.Income).groupBy(_.date)
    val expensesByDate =
      transferCandidates.filter(_.kind == TransactionKind.Expense).groupBy(_.date)
    // What is the same for all expenses of a day, or for all incomes of an expense, is calculated once
    val compared = for {
      (date, expenses) <- expensesByDate.toList.sortBy((date, _) => date).reverseIterator
      nearIncomes       = (-MaxDaysApart to MaxDaysApart).toList
                      .flatMap(days => incomes.getOrElse(date.plusDays(days.toLong), Nil))
      currencies = nearIncomes
                     .flatMap(income => budgetAccounts.get(income.budgetAccountId))
                     .map(_.currency)
                     .distinct
      expense    <- expenses.reverseIterator
      sentMinorIn = sentMinor(expense, currencies, budgetAccounts, fxTable)
      income     <- nearIncomes.iterator
    } yield (expense, income, sentMinorIn)
    val pairs = compared
      .take(MaxCompared)
      .filterNot((expense, income, _) => rejected((expense.id, income.id)))
      .flatMap((expense, income, sentMinorIn) =>
        score(expense, income, budgetAccounts, sentMinorIn)
          .filter(_ >= minScore)
          .map(TransferSuggestion(expense, income, _))
      )
      .take(MaxKept)
      .toList
    // The id breaks ties, so that the same data always gives the same pairs.
    val (selectedSuggestions, _) = pairs
      .sortBy(m => (-m.score, m.expense.date, m.expense.id.value, m.income.id.value))
      .foldLeft((List.empty[TransferSuggestion], Set.empty[TransactionId])) {
        case ((keptTransferSuggestions, usedTransactionIds), m) =>
          if (usedTransactionIds(m.expense.id) || usedTransactionIds(m.income.id))
            (keptTransferSuggestions, usedTransactionIds)
          else (m :: keptTransferSuggestions, usedTransactionIds + m.expense.id + m.income.id)
      }
    selectedSuggestions.reverse
  }

}
