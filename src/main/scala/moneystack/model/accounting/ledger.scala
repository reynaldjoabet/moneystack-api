package moneystack.model.accounting

import java.time.{Instant, LocalDate}
import java.util.UUID

import scala.math.BigDecimal.RoundingMode

import moneystack.model.money.{AmountMinor, CurrencyCode, PriceMinor}
import moneystack.model.text.{FreeText, Title}
import resourceserver.model.jose.Subject

// ---------- Chart of accounts ----------

enum RootType derives CanEqual {
  case Asset, Liability, Equity, Income, Expense
}

enum Side derives CanEqual {

  case Debit, Credit

  def opposite: Side = this match {
    case Debit  => Credit
    case Credit => Debit
  }

}

object Side {

  def parse(s: String): Either[String, Side] = s.toLowerCase match {
    case "debit"  => Right(Debit)
    case "credit" => Right(Credit)
    case o        => Left(s"unknown side: $o")
  }

  def render(s: Side): String = s.toString.toLowerCase

}

/**
  * Account types and the statement section each one lands in.
  */
enum AccountType(val root: RootType, val key: String) derives CanEqual {

  case Cash                  extends AccountType(RootType.Asset, "cash")
  case Bank                  extends AccountType(RootType.Asset, "bank")
  case AccountsReceivable    extends AccountType(RootType.Asset, "accounts_receivable")
  case Inventory             extends AccountType(RootType.Asset, "inventory")
  case OtherCurrentAsset     extends AccountType(RootType.Asset, "other_current_asset")
  case FixedAsset            extends AccountType(RootType.Asset, "fixed_asset")
  case NonCurrentAsset       extends AccountType(RootType.Asset, "non_current_asset")
  case AccountsPayable       extends AccountType(RootType.Liability, "accounts_payable")
  case CreditCard            extends AccountType(RootType.Liability, "credit_card")
  case TaxPayable            extends AccountType(RootType.Liability, "tax_payable")
  case OtherCurrentLiability extends AccountType(RootType.Liability, "other_current_liability")
  case LongTermLiability     extends AccountType(RootType.Liability, "long_term_liability")
  case Equity                extends AccountType(RootType.Equity, "equity")
  case Income                extends AccountType(RootType.Income, "income")
  case OtherIncome           extends AccountType(RootType.Income, "other_income")
  case CostOfSales           extends AccountType(RootType.Expense, "cost_of_sales")
  case Expense               extends AccountType(RootType.Expense, "expense")
  case OtherExpense          extends AccountType(RootType.Expense, "other_expense")

  /**
    * The side on which a positive balance accrues.
    */
  def normalBalance: Side = root match {
    case RootType.Asset | RootType.Expense                      => Side.Debit
    case RootType.Liability | RootType.Equity | RootType.Income => Side.Credit
  }

  /**
    * Accounts that money moves through: bank feeds and settlements use these.
    */
  def isMoney: Boolean = this == Cash || this == Bank || this == CreditCard

}

object AccountType {

  def parse(s: String): Either[String, AccountType] =
    values.find(_.key == s.toLowerCase).toRight(s"unknown account type: $s")

  def render(t: AccountType): String = t.key

}

final case class LedgerAccount(
    id: LedgerAccountId,
    code: AccountCode,
    name: Title,
    accountType: AccountType,
    currency: CurrencyCode,
    parentId: Option[LedgerAccountId],
    active: Boolean,
    createdAt: Instant
)

// ---------- Journal ----------

/**
  * What produced an entry; `(source, sourceId)` is unique across the journal.
  */
enum JournalSource(val key: String) derives CanEqual {

  case Manual              extends JournalSource("manual")
  case Reversal            extends JournalSource("reversal")
  case Invoice             extends JournalSource("invoice")
  case Bill                extends JournalSource("bill")
  case Receipt             extends JournalSource("receipt")
  case BillPayment         extends JournalSource("bill_payment")
  case FxRealized          extends JournalSource("fx_realized")
  case InventoryIssue      extends JournalSource("inventory_issue")
  case InventoryAdjustment extends JournalSource("inventory_adjustment")
  case BankTransaction     extends JournalSource("bank_transaction")
  case MoneyIn             extends JournalSource("money_in")
  case MoneyOut            extends JournalSource("money_out")
  case Transfer            extends JournalSource("transfer")

}

object JournalSource {

  def parse(s: String): Either[String, JournalSource] =
    values.find(_.key == s.toLowerCase).toRight(s"unknown journal source: $s")

  def render(s: JournalSource): String = s.key

}

/**
  * A line as submitted, in the entry's currency. `contactId` tags the counterparty.
  */
final case class JournalLine(
    accountId: LedgerAccountId,
    side: Side,
    amountMinor: PriceMinor,
    contactId: Option[ContactId]
)

/**
  * A persisted line: the submitted amount plus its value in the ledger's base currency.
  */
final case class PostedJournalLine(
    lineNo: Int,
    accountId: LedgerAccountId,
    side: Side,
    amountMinor: PriceMinor,
    baseAmountMinor: AmountMinor,
    contactId: Option[ContactId]
)

final case class JournalHeader(
    id: JournalEntryId,
    date: LocalDate,
    reference: Option[JournalRef],
    memo: Option[FreeText],
    currency: CurrencyCode,
    exchangeRate: ExchangeRate,
    source: JournalSource,
    sourceId: Option[UUID],
    createdBy: Option[Subject],
    createdAt: Instant
)

/**
  * Entries are immutable once posted; corrections go through a reversing entry.
  */
final case class JournalEntry(header: JournalHeader, lines: List[PostedJournalLine])

final case class FxRate(currency: CurrencyCode, date: LocalDate, rate: ExchangeRate)

/**
  * Closes the books through `lockThrough`. An optional window inside the locked period can be
  * temporarily reopened for adjustments.
  */
final case class LedgerLock(
    lockThrough: LocalDate,
    unlockFrom: Option[LocalDate],
    unlockTo: Option[LocalDate],
    reason: FreeText,
    updatedBy: Subject,
    updatedAt: Instant
) {

  def locks(date: LocalDate): Boolean = {
    val reopened = (unlockFrom, unlockTo) match {
      case (Some(from), Some(to)) => !date.isBefore(from) && !date.isAfter(to)
      case _                      => false
    }
    !date.isAfter(lockThrough) && !reopened
  }

}

/**
  * Per-account debit/credit sums in base currency.
  */
final case class AccountTotals(accountId: LedgerAccountId, debitMinor: Long, creditMinor: Long)

/**
  * One posted line joined with its entry header, in base currency (general-ledger input).
  */
final case class GeneralLedgerPosting(
    entryId: JournalEntryId,
    date: LocalDate,
    reference: Option[JournalRef],
    memo: Option[FreeText],
    accountId: LedgerAccountId,
    side: Side,
    baseAmountMinor: AmountMinor
)

// ---------- Errors ----------

enum LedgerError derives CanEqual {

  // journal
  case TooFewLines
  case Unbalanced(debitMinor: Long, creditMinor: Long)
  case AmountTooLarge
  case UnknownAccount(id: LedgerAccountId)
  case InactiveAccount(code: AccountCode)
  case CurrencyMismatch(code: AccountCode, account: CurrencyCode, entry: CurrencyCode)
  case PeriodLocked(date: LocalDate, lockThrough: LocalDate)
  case MissingExchangeRate(currency: CurrencyCode, date: LocalDate)
  case DuplicateAccountCode(code: AccountCode)
  case UnknownParent(id: LedgerAccountId)
  case ParentTypeMismatch(parent: RootType, child: RootType)
  case EntryNotFound(id: JournalEntryId)
  case AlreadyReversed(id: JournalEntryId, reversal: JournalEntryId)
  case DuplicatePosting(source: JournalSource, sourceId: UUID)
  case InvalidPeriod(from: LocalDate, to: LocalDate)
  // catalog
  case DuplicateCode(kind: String, code: String)
  case UnknownContact(id: ContactId)
  case InactiveContact(id: ContactId)
  case ContactKindMismatch(id: ContactId, expected: String)
  case UnknownTaxRate(id: TaxRateId)
  case InactiveTaxRate(code: TaxCode)
  case UnknownItem(id: ItemId)
  case InactiveItem(sku: Sku)
  case NotAnInventoryItem(sku: Sku)
  case WrongAccountType(code: AccountCode, expected: String)
  // documents & settlements
  case NoLines
  case ZeroTotal
  case LineAccountRequired(lineNo: Int)
  case LinePriceRequired(lineNo: Int)
  case DueBeforeIssue(date: LocalDate, dueDate: LocalDate)
  case InsufficientStock(sku: Sku, onHand: BigDecimal, requested: BigDecimal)
  case StockAlreadyConsumed(sku: Sku, onHand: BigDecimal, received: BigDecimal)
  case DocumentNotFound(id: DocumentId)
  case SettlementNotFound(id: SettlementId)
  case AlreadyVoided(on: LocalDate)
  case DocumentHasPayments
  case VoidBeforeIssue(issued: LocalDate, voided: LocalDate)
  case AllocationMismatch(documentId: DocumentId, reason: String)
  case OverAllocation(documentId: DocumentId, openMinor: Long, requestedMinor: Long)
  // banking
  case BankTransactionNotFound(id: BankTransactionId)
  case InvalidTransactionState(status: String, action: String)
  case InvalidRule(reason: String)
  // drafts, recurring documents, cash and reconciliation
  case DraftNotFound(id: DraftId)
  case RecurringDocumentNotFound(id: RecurringDocumentId)
  case InvalidDraft(reason: String)
  case ReconciliationNotFound(id: ReconciliationId)
  case ReconciliationClosed
  case ReconciliationUnbalanced(differenceMinor: Long)
  case LineNotOnAccount(entryId: JournalEntryId, lineNo: Int)

}

// ---------- Rules ----------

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
      val ofSide = indexed.filter(_._1.side == side)
      if (ofSide.isEmpty) Nil
      else {
        val rounded = ofSide.map { case (l, i) => i -> convert(minor(l), exchangeRate) }
        val drift   = convert(ofSide.map(p => minor(p._1)).sum, exchangeRate) - rounded.map(_._2).sum
        val largest = ofSide.maxBy(p => minor(p._1))._2
        rounded.map { case (i, b) => i -> (if (i == largest) b + drift else b) }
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
