package moneystack.model.accounting

import scala.math.BigDecimal.RoundingMode

import moneystack.model.error.LedgerError
import moneystack.model.money.Bps

object Trade {

  def controlAccount(documentKind: DocumentKind): LedgerAccountId = documentKind match {
    case DocumentKind.Invoice => SystemAccounts.Receivables.id
    case DocumentKind.Bill    => SystemAccounts.Payables.id
  }

  def taxAccount(documentKind: DocumentKind): LedgerAccountId = documentKind match {
    case DocumentKind.Invoice => SystemAccounts.TaxPayable.id
    case DocumentKind.Bill    => SystemAccounts.InputTax.id
  }

  def settlementSeries(documentKind: DocumentKind): String = documentKind match {
    case DocumentKind.Invoice => "receipt"
    case DocumentKind.Bill    => "bill_payment"
  }

  def contactFor(
      contact: Option[Contact],
      contactId: ContactId,
      contactKind: ContactKind
  ): Either[LedgerError, Contact] =
    contact match {
      case None                             => Left(LedgerError.UnknownContact(contactId))
      case Some(x) if x.kind != contactKind =>
        Left(LedgerError.ContactKindMismatch(contactId, contactKind.key))
      case Some(x) if !x.active => Left(LedgerError.InactiveContact(contactId))
      case Some(x)              => Right(x)
    }

  def lineAmount(
      quantity: BigDecimal,
      unitPriceMinor: Long
  ): Long = (quantity * unitPriceMinor).setScale(0, RoundingMode.HALF_EVEN).toLongExact

  def lineTax(amountMinor: Long, taxBps: Option[Bps]): Long =
    taxBps.fold(0L)(bps =>
      (BigDecimal(amountMinor) * bps.value / 10_000).setScale(0, RoundingMode.HALF_EVEN).toLongExact
    )

  /**
    * Journal lines for a document: the receivable/payable first, then one line per non-zero
    * document line, then one per tax rate (in order of appearance).
    */
  def postingLines(
      documentKind: DocumentKind,
      contactId: ContactId,
      documentLines: List[DocumentLine],
      controlAccountId: LedgerAccountId,
      taxAccountId: LedgerAccountId
  ): List[JournalLine] = {
    val lineSide = documentKind.controlSide.opposite
    val total    = documentLines.map(l => l.amountMinor.plus(l.taxMinor)).total
    val taxes    = documentLines.flatMap(l => l.taxRateId.map(_ -> l.taxMinor))
    val taxSums  = taxes
      .map((taxRateId, _) => taxRateId)
      .distinct
      .map(id =>
        taxes.filter((taxRateId, _) => taxRateId == id).map((_, taxMinor) => taxMinor).total
      )

    // Ledger.line works in plain minor units (Long), like the rest of the ledger engine.
    Ledger.line(controlAccountId, documentKind.controlSide, total.value, Some(contactId)).toList ++
      documentLines.flatMap(l => Ledger.line(l.accountId, lineSide, l.amountMinor.value, None)) ++
      taxSums.flatMap(sum => Ledger.line(taxAccountId, lineSide, sum.value, None))
  }

  /**
    * Base-currency value of each non-zero document line, read back from the posted entry.
    */
  def lineBases(
      posted: List[PostedJournalLine],
      documentLines: List[DocumentLine]
  ): Map[Int, Long] =
    documentLines
      .filterNot(_.amountMinor.isZero)
      .zip(posted.drop(1))
      .map { case (l, p) => l.lineNo -> (p.baseAmountMinor.value: Long) }
      .toMap

  def status(document: Document, paidMinor: Long): DocumentStatus =
    if (document.voidedOn.isDefined) DocumentStatus.Void
    else if (paidMinor >= document.totalMinor.value) DocumentStatus.Paid
    else if (paidMinor > 0L) DocumentStatus.PartiallyPaid
    else DocumentStatus.Open

  /**
    * The share of a document's booked base amount that an allocation clears. The allocation that
    * completes payment takes whatever is left, so the receivable/payable nets to exactly zero.
    */
  def documentBase(
      document: Document,
      paidMinor: Long,
      paidBaseMinor: Long,
      amountMinor: Long
  ): Long =
    if (paidMinor + amountMinor == document.totalMinor.value)
      document.controlBaseMinor.value - paidBaseMinor
    else Ledger.convert(amountMinor, document.exchangeRate)

  /**
    * Realised exchange difference on a settlement, in base currency. `diff` is the sum of (base at
    * settlement rate - base at document rate); positive is a gain on receipts and a loss on
    * payments.
    */
  def fxLines(
      documentKind: DocumentKind,
      contactId: ContactId,
      diff: Long,
      controlAccountId: LedgerAccountId,
      fxAccountId: LedgerAccountId
  ): List[JournalLine] =
    Ledger.line(controlAccountId, documentKind.controlSide, diff, Some(contactId)).toList ++
      Ledger.line(fxAccountId, documentKind.controlSide.opposite, diff, None).toList

}
