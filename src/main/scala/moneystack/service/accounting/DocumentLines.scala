package moneystack.service.accounting

import moneystack.model.accounting.*
import moneystack.model.error.LedgerError
import moneystack.model.money.AmountMinor
import cats.syntax.all.*

/**
  * The lines of an invoice or bill, from what was sent.
  */
object DocumentLines {

  /**
    * Resolves submitted lines against the catalogue: accounts, prices, tax and amounts.
    */
  def resolve(
      documentKind: DocumentKind,
      newDocumentLines: List[NewDocumentLine],
      items: Map[ItemId, Item],
      rates: Map[TaxRateId, TaxRate]
  ): Either[LedgerError, List[DocumentLine]] =
    newDocumentLines.zipWithIndex.traverse { case (newDocumentLine, index) =>
      val lineNumber = index + 1
      for {
        item <- newDocumentLine.itemId.traverse(id =>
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
                                 newDocumentLine.accountId.getOrElse(
                                   if (documentKind == DocumentKind.Invoice) item.incomeAccountId
                                   else item.expenseAccountId
                                 )
                               )
                             case None =>
                               newDocumentLine.accountId.toRight(
                                 LedgerError.LineAccountRequired(lineNumber)
                               )
                           }
        price <- newDocumentLine.unitPriceMinor
                   .orElse(
                     item.flatMap(it =>
                       if (documentKind == DocumentKind.Invoice) it.sellPriceMinor
                       else it.costPriceMinor
                     )
                   )
                   .toRight(LedgerError.LinePriceRequired(lineNumber))
        taxRate <- newDocumentLine.taxRateId.traverse(id =>
                     rates
                       .get(id)
                       .toRight(LedgerError.UnknownTaxRate(id))
                       .flatMap(r => Either.cond(r.active, r, LedgerError.InactiveTaxRate(r.code)))
                   )
        amount = Trade.lineAmount(newDocumentLine.quantity.value, price.value)
        _     <- Either.cond(amount <= Ledger.MaxMinor, (), LedgerError.AmountTooLarge)
      } yield {
        val tax = Trade.lineTax(amount, taxRate.map(_.rateBps))
        DocumentLine(
          lineNumber,
          newDocumentLine.itemId,
          newDocumentLine.description,
          newDocumentLine.quantity,
          price,
          ledgerAccountId,
          newDocumentLine.taxRateId,
          taxRate.map(_.rateBps),
          AmountMinor.assume(amount),
          AmountMinor.assume(tax)
        )
      }
    }

}
