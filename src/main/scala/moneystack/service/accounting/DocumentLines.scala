package moneystack.service.accounting

import moneystack.http.request.accounting.NewLine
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
      newLines: List[NewLine],
      items: Map[ItemId, Item],
      rates: Map[TaxRateId, TaxRate]
  ): Either[LedgerError, List[DocumentLine]] =
    newLines.zipWithIndex.traverse { case (newLine, index) =>
      val lineNumber = index + 1
      for {
        item <- newLine.itemId.traverse(id =>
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
                                 newLine.accountId.getOrElse(
                                   if (documentKind == DocumentKind.Invoice) item.incomeAccountId
                                   else item.expenseAccountId
                                 )
                               )
                             case None =>
                               newLine.accountId.toRight(
                                 LedgerError.LineAccountRequired(lineNumber)
                               )
                           }
        price <- newLine.unitPriceMinor
                   .orElse(
                     item.flatMap(it =>
                       if (documentKind == DocumentKind.Invoice) it.sellPriceMinor
                       else it.costPriceMinor
                     )
                   )
                   .toRight(LedgerError.LinePriceRequired(lineNumber))
        taxRate <- newLine.taxRateId.traverse(id =>
                     rates
                       .get(id)
                       .toRight(LedgerError.UnknownTaxRate(id))
                       .flatMap(r => Either.cond(r.active, r, LedgerError.InactiveTaxRate(r.code)))
                   )
        amount = Trade.lineAmount(newLine.quantity.value, price.value)
        _     <- Either.cond(amount <= Ledger.MaxMinor, (), LedgerError.AmountTooLarge)
      } yield {
        val tax = Trade.lineTax(amount, taxRate.map(_.rateBps))
        DocumentLine(
          lineNumber,
          newLine.itemId,
          newLine.description,
          newLine.quantity,
          price,
          ledgerAccountId,
          newLine.taxRateId,
          taxRate.map(_.rateBps),
          AmountMinor.assume(amount),
          AmountMinor.assume(tax)
        )
      }
    }

}
