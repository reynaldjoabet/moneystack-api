package moneystack.service.accounting

import java.time.temporal.ChronoUnit
import java.time.LocalDate

import scala.math.BigDecimal.RoundingMode

import moneystack.model.accounting.*
import moneystack.model.money.{AmountMinor, Bps, CurrencyCode}
import moneystack.model.text.Title

/**
  * Sub-ledger statements as pure functions. All totals are in the ledger's base currency.
  */
object TradeReports {

  // ---- receivables / payables aging ----

  final case class AgingBuckets(
      currentMinor: AmountMinor,
      days1To30Minor: AmountMinor,
      days31To60Minor: AmountMinor,
      days61To90Minor: AmountMinor,
      over90Minor: AmountMinor,
      totalMinor: AmountMinor
  )

  final case class AgingDocument(
      documentId: DocumentId,
      number: String,
      contactId: ContactId,
      dueDate: LocalDate,
      daysOverdue: Long,
      currency: CurrencyCode,
      openMinor: AmountMinor,
      openBaseMinor: AmountMinor
  )

  final case class ContactAging(contactId: ContactId, name: Title, buckets: AgingBuckets)

  final case class Aging(
      kind: DocumentKind,
      asOf: LocalDate,
      currency: CurrencyCode,
      rows: List[ContactAging],
      totals: AgingBuckets,
      documents: List[AgingDocument]
  )

  /**
    * Buckets each open document by days past due as of `asOf`: current, 1-30, 31-60, 61-90, 90+.
    */
  def aging(
      documentKind: DocumentKind,
      asOf: LocalDate,
      currency: CurrencyCode,
      contacts: List[Contact],
      openItems: List[OpenItem]
  ): Aging = {
    val unsettledOpenItems = openItems.filter(_.openMinor > 0L)
    val agingDocuments     = unsettledOpenItems.map { i =>
      AgingDocument(
        i.documentId,
        i.number,
        i.contactId,
        i.dueDate,
        ChronoUnit.DAYS.between(i.dueDate, asOf).max(0L),
        i.currency,
        minor(i.openMinor),
        minor(i.openBaseMinor)
      )
    }
    val names         = contacts.map(c => c.id -> c.name).toMap
    val contactAgings = agingDocuments
      .groupBy(_.contactId)
      .toList
      .flatMap { case (id, ds) =>
        names.get(id).map(name => ContactAging(id, name, buckets(ds)))
      }
      .sortBy(_.name: String)
    Aging(
      documentKind,
      asOf,
      currency,
      contactAgings,
      buckets(agingDocuments),
      agingDocuments.sortBy(d => (-d.daysOverdue, d.number))
    )
  }

  private def buckets(agingDocuments: List[AgingDocument]): AgingBuckets = {
    def bucket(daysOverdue: Long): Int = daysOverdue match {
      case 0L            => 0
      case n if n <= 30L => 1
      case n if n <= 60L => 2
      case n if n <= 90L => 3
      case _             => 4
    }
    val sums =
      agingDocuments
        .groupMap(d => bucket(d.daysOverdue))(_.openBaseMinor)
        .view
        .mapValues(_.total)
        .toMap
    def in(i: Int) = sums.getOrElse(i, AmountMinor.Zero)
    AgingBuckets(in(0), in(1), in(2), in(3), in(4), agingDocuments.map(_.openBaseMinor).total)
  }

  // ---- sales tax liability ----

  final case class SalesTaxLine(
      taxRateId: TaxRateId,
      code: TaxCode,
      name: Title,
      rateBps: Bps,
      salesTaxableMinor: AmountMinor,
      taxCollectedMinor: AmountMinor,
      purchasesTaxableMinor: AmountMinor,
      taxPaidMinor: AmountMinor,
      netMinor: AmountMinor
  )

  final case class SalesTax(
      from: LocalDate,
      to: LocalDate,
      currency: CurrencyCode,
      rows: List[SalesTaxLine],
      totalCollectedMinor: AmountMinor,
      totalPaidMinor: AmountMinor,
      netPayableMinor: AmountMinor
  )

  /**
    * Tax charged on invoices less tax recoverable on bills, per rate.
    */
  def salesTax(
      from: LocalDate,
      to: LocalDate,
      currency: CurrencyCode,
      taxRates: List[TaxRate],
      taxActivities: List[TaxActivity]
  ): SalesTax = {
    def of(taxRateId: TaxRateId, documentKind: DocumentKind) =
      taxActivities
        .find(a => a.taxRateId == taxRateId && a.kind == documentKind)
        .fold((0L, 0L))(a => (a.taxableBaseMinor, a.taxBaseMinor))

    val salesTaxLines =
      taxRates
        .filter(r => taxActivities.exists(_.taxRateId == r.id))
        .sortBy(_.code.value: String)
        .map { r =>
          val (salesTaxable, collected) = of(r.id, DocumentKind.Invoice)
          val (purchTaxable, paid)      = of(r.id, DocumentKind.Bill)
          SalesTaxLine(
            r.id,
            r.code,
            r.name,
            r.rateBps,
            minor(salesTaxable),
            minor(collected),
            minor(purchTaxable),
            minor(paid),
            minor(collected - paid)
          )
        }
    val collected = salesTaxLines.map(_.taxCollectedMinor).total
    val paidMinor = salesTaxLines.map(_.taxPaidMinor).total
    SalesTax(from, to, currency, salesTaxLines, collected, paidMinor, collected.minus(paidMinor))
  }

  // ---- inventory valuation ----

  final case class ItemValuation(
      itemId: ItemId,
      sku: Sku,
      name: Title,
      quantity: BigDecimal,
      valueMinor: AmountMinor,
      averageCostMinor: Option[BigDecimal]
  )

  final case class InventoryValuation(
      asOf: LocalDate,
      currency: CurrencyCode,
      rows: List[ItemValuation],
      totalValueMinor: AmountMinor
  )

  def inventoryValuation(
      asOf: LocalDate,
      currency: CurrencyCode,
      items: List[Item],
      stocks: List[Stock]
  ): InventoryValuation = {
    val byItem         = stocks.map(stock => stock.itemId -> stock).toMap
    val itemValuations =
      items.filter(_.kind == ItemKind.Inventory).sortBy(_.sku.value: String).map { i =>
        val stock       = byItem.getOrElse(i.id, Stock(i.id, BigDecimal(0), 0L))
        val averageCost = Option.when(stock.quantity > 0)(
          (BigDecimal(stock.valueMinor) / stock.quantity).setScale(4, RoundingMode.HALF_EVEN)
        )
        ItemValuation(i.id, i.sku, i.name, stock.quantity, minor(stock.valueMinor), averageCost)
      }
    InventoryValuation(asOf, currency, itemValuations, itemValuations.map(_.valueMinor).total)
  }

  private def minor(l: Long): AmountMinor = AmountMinor.assume(l)

}
