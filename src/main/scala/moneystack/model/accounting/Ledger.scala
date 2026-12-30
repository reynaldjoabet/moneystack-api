package moneystack.model.accounting

import scala.math.BigDecimal.RoundingMode

import moneystack.model.error.LedgerError
import moneystack.model.money.{AmountMinor, CurrencyCode, PriceMinor}

object Ledger {

  /**
    * The most that a line of an entry can be, in the smallest unit of its currency and of the base
    * currency. Reports add up many entries in a `Long`, and an entry cannot be deleted, so one that
    * is too large would break them for good.
    */
  val MaxMinor: Long = 100_000_000_000_000L

  /**
    * An entry needs two or more lines whose debits equal its credits, all on active accounts
    * (reversals may touch since-deactivated ones). A foreign-currency account only takes entries in
    * its own currency; base-currency accounts take any currency at the entry's rate.
    */
  def validate(
      journalLines: List[JournalLine],
      entryCurrency: CurrencyCode,
      baseCurrency: CurrencyCode,
      ledgerAccounts: Map[LedgerAccountId, LedgerAccount],
      allowInactive: Boolean = false
  ): Either[LedgerError, Unit] = {
    val debit  = total(journalLines, Side.Debit)
    val credit = total(journalLines, Side.Credit)

    def check(journalLine: JournalLine): Option[LedgerError] =
      ledgerAccounts.get(journalLine.accountId) match {
        case None                                                                 => Some(LedgerError.UnknownAccount(journalLine.accountId))
        case Some(a) if !a.active && !allowInactive                               => Some(LedgerError.InactiveAccount(a.code))
        case Some(a) if a.currency != baseCurrency && a.currency != entryCurrency =>
          Some(LedgerError.CurrencyMismatch(a.code, a.currency, entryCurrency))
        case Some(_) => None
      }

    if (journalLines.sizeIs < 2) Left(LedgerError.TooFewLines)
    else if (journalLines.exists(minor(_) > MaxMinor)) Left(LedgerError.AmountTooLarge)
    else if (debit != credit) Left(LedgerError.Unbalanced(debit, credit))
    else journalLines.iterator.map(check).collectFirst { case Some(err) => err }.toLeft(())
  }

  /**
    * Validates `journalLines` and values them at the header's rate.
    */
  def entry(
      header: JournalHeader,
      journalLines: List[JournalLine],
      baseCurrency: CurrencyCode,
      ledgerAccounts: Map[LedgerAccountId, LedgerAccount],
      allowInactive: Boolean = false
  ): Either[LedgerError, JournalEntry] =
    validate(journalLines, header.currency, baseCurrency, ledgerAccounts, allowInactive)
      .map(_ => JournalEntry(header, toBase(journalLines, header.exchangeRate)))
      .filterOrElse(
        _.lines.forall(_.baseAmountMinor.value <= MaxMinor),
        LedgerError.AmountTooLarge
      )

  /**
    * `round(minor * exchangeRate)`, half-even.
    */
  def convert(minor: Long, exchangeRate: ExchangeRate): Long =
    (BigDecimal(minor) * exchangeRate.value).setScale(0, RoundingMode.HALF_EVEN).toLongExact

  /**
    * Converts each line to base currency. Lines are rounded half-even, then the rounding drift on
    * each side is absorbed by that side's largest line, so both sides total
    * `round(entryTotal * exchangeRate)` and the entry stays balanced in base currency.
    * Deterministic, so a reversal of the same lines at the same rate cancels exactly.
    */
  def toBase(
      journalLines: List[JournalLine],
      exchangeRate: ExchangeRate
  ): List[PostedJournalLine] = {
    val indexed = journalLines.zipWithIndex

    val base: Map[Int, Long] = Side.values.toList.flatMap { side =>
      val linesOnSide = indexed.filter((journalLine, _) => journalLine.side == side)
      if (linesOnSide.isEmpty) Nil
      else {
        val rounded = linesOnSide.map { case (l, i) => i -> convert(minor(l), exchangeRate) }
        val drift   = convert(
          linesOnSide.map((journalLine, _) => minor(journalLine)).sum,
          exchangeRate
        ) - rounded.map((_, amountMinor) => amountMinor).sum
        val (_, largestLineIndex) = linesOnSide.maxBy((journalLine, _) => minor(journalLine))
        rounded.map { case (i, b) => i -> (if (i == largestLineIndex) b + drift else b) }
      }
    }.toMap

    indexed.map { case (l, i) =>
      PostedJournalLine(
        i + 1,
        l.accountId,
        l.side,
        l.amountMinor,
        AmountMinor.assume(base(i)),
        l.contactId
      )
    }
  }

  /**
    * The lines that cancel `journalEntry` when posted at its original rate.
    */
  def reversalOf(journalEntry: JournalEntry): List[JournalLine] =
    journalEntry.lines.map(l =>
      JournalLine(l.accountId, l.side.opposite, l.amountMinor, l.contactId)
    )

  /**
    * Balance in the account's normal direction (positive = the usual state).
    */
  def balance(accountType: AccountType, debitMinor: Long, creditMinor: Long): Long =
    accountType.normalBalance match {
      case Side.Debit  => debitMinor - creditMinor
      case Side.Credit => creditMinor - debitMinor
    }

  /**
    * A line for `amount` on `side`, or none when the amount is zero. Negative amounts flip the
    * side.
    */
  def line(
      ledgerAccountId: LedgerAccountId,
      side: Side,
      amount: Long,
      contactId: Option[ContactId]
  ): Option[JournalLine] =
    if (amount == 0L) None
    else if (amount > 0L)
      Some(JournalLine(ledgerAccountId, side, PriceMinor.assume(amount), contactId))
    else Some(JournalLine(ledgerAccountId, side.opposite, PriceMinor.assume(-amount), contactId))

  private def total(journalLines: List[JournalLine], side: Side): Long =
    journalLines.filter(_.side == side).map(minor).sum

  private def minor(journalLine: JournalLine): Long = journalLine.amountMinor.value

}
