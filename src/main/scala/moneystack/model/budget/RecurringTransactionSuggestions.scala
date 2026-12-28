package moneystack.model.budget

import java.time.LocalDate

import moneystack.model.money.CurrencyCode
import moneystack.model.text.Title
import moneystack.model.Frequency

/**
  * Past transactions of one account that may be a recurring one: with the same payee, or without
  * one the same title, and for about the same amount. The title, category and amount are those of
  * the last one. The gaps are the fewest and the most days from one to the next, without the few
  * that are out of step, as after a payment that was missed. `transactionIds` has the newest ones
  * first, and one for each day.
  */
final case class RepeatedTransactionGroup(
    budgetAccountId: BudgetAccountId,
    txKind: TransactionKind,
    payeeId: Option[PayeeId],
    title: Title,
    categoryId: Option[CategoryId],
    amountMinor: Long,
    lastDate: LocalDate,
    count: Int,
    shortestGap: Int,
    longestGap: Int,
    transactionIds: List[TransactionId]
)

/**
  * A recurring transaction the user may want to make: it has what `NewRecurringTransaction` asks
  * for, and starts on `nextDue`. `transactionIds` can be its `pastTransactionIds`.
  */
final case class RecurringTransactionSuggestion(
    budgetAccountId: BudgetAccountId,
    txKind: TransactionKind,
    payeeId: Option[PayeeId],
    title: Title,
    categoryId: Option[CategoryId],
    amountMinor: Long,
    currency: CurrencyCode,
    frequency: Frequency,
    interval: Int,
    lastDate: LocalDate,
    nextDue: LocalDate,
    count: Int,
    transactionIds: List[TransactionId]
)

/**
  * Finds how often a group of repeated transactions comes back.
  */
object RecurringTransactionSuggestions {

  /**
    * Far enough back to see something yearly three times.
    */
  val MonthsBack = 25L

  /**
    * How many times something has to happen: two times is one gap, which says nothing about the
    * next.
    */
  val MinCount = 3

  /**
    * The most transactions that a suggestion names, and that a new recurring transaction can take
    * over. Something weekly has 109 of them in `MonthsBack`.
    */
  val MaxTransactions = 120

  /**
    * Every gap between two payments is from `shortest` to `longest` days. A bank books a payment
    * some days late when it falls on a weekend, hence the room on both sides.
    */
  private final case class Rhythm(
      frequency: Frequency,
      interval: Int,
      shortest: Int,
      longest: Int
  )

  // Every four weeks is before every month, because its gap of exactly 28 days fits both
  private val Rhythms = List(
    Rhythm(Frequency.Weekly, 1, 6, 8),
    Rhythm(Frequency.Weekly, 2, 12, 16),
    Rhythm(Frequency.Weekly, 4, 28, 28),
    Rhythm(Frequency.Monthly, 1, 25, 36),
    Rhythm(Frequency.Monthly, 2, 56, 66),
    Rhythm(Frequency.Monthly, 3, 86, 96),
    Rhythm(Frequency.Monthly, 4, 116, 127),
    Rhythm(Frequency.Monthly, 6, 176, 189),
    Rhythm(Frequency.Yearly, 1, 360, 371)
  )

  /**
    * The shortest and the longest gap of each rhythm, for the query that looks for them.
    */
  val gapRanges: List[(Int, Int)] = Rhythms.map(rhythm => (rhythm.shortest, rhythm.longest))

  /**
    * Leaves out what has no steady rhythm, and what has stopped: nothing came for two times its
    * gap.
    */
  def from(
      repeatedTransactionGroups: List[RepeatedTransactionGroup],
      currencies: Map[BudgetAccountId, CurrencyCode],
      today: LocalDate
  ): List[RecurringTransactionSuggestion] =
    for {
      repeatedTransactionGroup <- repeatedTransactionGroups
      currency                 <- currencies.get(repeatedTransactionGroup.budgetAccountId).toList
      rhythm                   <-
        Rhythms
          .find(r =>
            repeatedTransactionGroup.shortestGap >= r.shortest && repeatedTransactionGroup.longestGap <= r.longest
          )
          .toList
      if !after(repeatedTransactionGroup.lastDate, rhythm, 2).isBefore(today)
    } yield RecurringTransactionSuggestion(
      repeatedTransactionGroup.budgetAccountId,
      repeatedTransactionGroup.txKind,
      repeatedTransactionGroup.payeeId,
      repeatedTransactionGroup.title,
      repeatedTransactionGroup.categoryId,
      repeatedTransactionGroup.amountMinor,
      currency,
      rhythm.frequency,
      rhythm.interval,
      repeatedTransactionGroup.lastDate,
      after(repeatedTransactionGroup.lastDate, rhythm, 1),
      repeatedTransactionGroup.count,
      repeatedTransactionGroup.transactionIds
    )

  private def after(date: LocalDate, rhythm: Rhythm, times: Int): LocalDate =
    date.plus(times.toLong * rhythm.interval, rhythm.frequency.unit)

}
