package moneystack.model.accounting

import java.time.LocalDate

import moneystack.model.accounting.LedgerApi.SystemAccounts
import moneystack.model.money.{AmountMinor, PriceMinor, Quantity}
import moneystack.model.text.FreeText
import cats.syntax.all.*

/**
  * The request and response shapes of invoices, bills, settlements and stock adjustments.
  */
object TradeApi {

  /**
    * Item lines default their account and price from the item; free lines need both.
    */
  final case class NewLine(
      itemId: Option[ItemId],
      description: Option[FreeText],
      quantity: Quantity,
      unitPriceMinor: Option[PriceMinor],
      accountId: Option[LedgerAccountId],
      taxRateId: Option[TaxRateId]
  )

  /**
    * Issued in the contact's currency; `dueDate` defaults to 30 days after `date`.
    */
  final case class NewDocument(
      contactId: ContactId,
      date: LocalDate,
      dueDate: Option[LocalDate],
      reference: Option[JournalRef],
      memo: Option[FreeText],
      exchangeRate: Option[ExchangeRate],
      lines: List[NewLine]
  )

  final case class NewAllocation(documentId: DocumentId, amountMinor: PriceMinor)

  /**
    * `accountId` is the cash, bank or card account the money moved through.
    */
  final case class NewSettlement(
      contactId: ContactId,
      date: LocalDate,
      accountId: LedgerAccountId,
      reference: Option[JournalRef],
      memo: Option[FreeText],
      exchangeRate: Option[ExchangeRate],
      allocations: List[NewAllocation]
  )

  /**
    * Positive `quantity` adds stock at `valueMinor` (default: quantity x item cost price); negative
    * removes it at moving average cost. The offset goes to `accountId` (default: Inventory
    * adjustments).
    */
  final case class NewAdjustment(
      itemId: ItemId,
      date: LocalDate,
      quantity: BigDecimal,
      valueMinor: Option[PriceMinor],
      accountId: Option[LedgerAccountId],
      reason: FreeText
  )

  final case class DocumentSummary(
      document: Document,
      paidMinor: AmountMinor,
      status: DocumentStatus
  )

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

  /**
    * Resolves submitted lines against the catalogue: accounts, prices, tax and amounts.
    */
  def resolveLines(
      documentKind: DocumentKind,
      newLines: List[NewLine],
      items: Map[ItemId, Item],
      rates: Map[TaxRateId, TaxRate]
  ): Either[LedgerError, List[DocumentLine]] =
    newLines.zipWithIndex.traverse { case (l, i) =>
      val no = i + 1
      for {
        item <- l.itemId.traverse(id =>
                  items
                    .get(id)
                    .toRight(LedgerError.UnknownItem(id))
                    .flatMap(it => Either.cond(it.active, it, LedgerError.InactiveItem(it.sku)))
                )
        ledgerAccountId <- item match {
                             case Some(item) if item.kind == ItemKind.Inventory =>
                               Right(
                                 if (documentKind == DocumentKind.Invoice) item.incomeAccountId
                                 else item.inventoryAccountId.getOrElse(SystemAccounts.Inventory.id)
                               )
                             case Some(item) =>
                               Right(
                                 l.accountId.getOrElse(
                                   if (documentKind == DocumentKind.Invoice) item.incomeAccountId
                                   else item.expenseAccountId
                                 )
                               )
                             case None =>
                               l.accountId.toRight(LedgerError.LineAccountRequired(no))
                           }
        price <- l.unitPriceMinor
                   .orElse(
                     item.flatMap(it =>
                       if (documentKind == DocumentKind.Invoice) it.sellPriceMinor
                       else it.costPriceMinor
                     )
                   )
                   .toRight(LedgerError.LinePriceRequired(no))
        taxRate <- l.taxRateId.traverse(id =>
                     rates
                       .get(id)
                       .toRight(LedgerError.UnknownTaxRate(id))
                       .flatMap(r => Either.cond(r.active, r, LedgerError.InactiveTaxRate(r.code)))
                   )
        amount = Trade.lineAmount(l.quantity.value, price.value)
        _     <- Either.cond(amount <= Ledger.MaxMinor, (), LedgerError.AmountTooLarge)
      } yield {
        val tax = Trade.lineTax(amount, taxRate.map(_.rateBps))
        DocumentLine(
          no,
          l.itemId,
          l.description,
          l.quantity,
          price,
          ledgerAccountId,
          l.taxRateId,
          taxRate.map(_.rateBps),
          AmountMinor.assume(amount),
          AmountMinor.assume(tax)
        )
      }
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

}
