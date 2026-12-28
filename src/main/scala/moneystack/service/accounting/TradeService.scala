package moneystack.service.accounting

import java.time.{Instant, LocalDate}
import java.util.UUID

import zio.*

import moneystack.model.accounting.*
import moneystack.model.accounting.LedgerApi.SystemAccounts
import moneystack.model.accounting.TradeApi
import moneystack.model.money.{AmountMinor, PriceMinor}
import moneystack.model.text.FreeText
import moneystack.repository.accounting.{
  ContactRepository,
  DocumentRepository,
  ItemRepository,
  JournalRepository,
  OfficeRepository,
  SettlementRepository,
  TaxRateRepository
}
import resourceserver.infra.CommonDatabase
import resourceserver.model.jose.Subject
import cats.syntax.all.*
import com.augustnagro.magnum.DbTx
import AccountingChecks.*

/**
  * Invoices and bills, receipts and bill payments, and the inventory they move. Each operation runs
  * in one transaction: the document, its journal entries, its stock moves and its history event are
  * written together or not at all.
  */
final class TradeService(database: CommonDatabase, posting: PostingService) {

  import TradeService.*

  private val base = posting.baseCurrency

  // ---- documents ----

  def createDocument(
      kind: DocumentKind,
      request: NewDocument,
      by: Subject
  ): IO[LedgerError, DocumentDetails] =
    Clock.instant.flatMap(now => database.runOrRollback(createDocumentIn(kind, request, by, now)))

  /**
    * Issues a document inside the caller's transaction, with its Issued event.
    */
  def createDocumentIn(kind: DocumentKind, request: NewDocument, by: Subject, now: Instant)(using
      DbTx
  ): R[DocumentDetails] = {
    val itemMap = ItemRepository.list.map(i => i.id -> i).toMap
    val due     = request.dueDate.getOrElse(request.date.plusDays(30))
    for {
      contact <-
        contactFor(ContactRepository.find(request.contactId), request.contactId, kind.contactKind)
      _     <- check(request.lines.nonEmpty, LedgerError.NoLines)
      _     <- check(!due.isBefore(request.date), LedgerError.DueBeforeIssue(request.date, due))
      lines <-
        resolveLines(kind, request.lines, itemMap, TaxRateRepository.list.map(r => r.id -> r).toMap)
      _ <- check(
             lines.map(l => l.amountMinor.plus(l.taxMinor)).total.isPositive,
             LedgerError.ZeroTotal
           )
      rate            <- posting.rate(contact.currency, request.exchangeRate, request.date)
      documentDetails <- issue(
                           kind,
                           DocumentId.assume(UUID.randomUUID()),
                           contact,
                           request,
                           due,
                           rate,
                           lines,
                           itemMap,
                           posting.chart,
                           by,
                           now
                         )
      _ =
        OfficeRepository.addEvent(
          DocumentEvent(documentDetails.document.id, DocumentEventKind.Issued, None, Some(by), now)
        )
    } yield documentDetails
  }

  private def issue(
      kind: DocumentKind,
      id: DocumentId,
      contact: Contact,
      request: NewDocument,
      due: LocalDate,
      rate: ExchangeRate,
      lines: List[DocumentLine],
      itemMap: Map[ItemId, Item],
      chart: Map[AccountId, Account],
      by: Subject,
      now: Instant
  )(using DbTx): R[DocumentDetails] = {
    val subtotal = lines.map(_.amountMinor).total
    val tax      = lines.map(_.taxMinor).total
    val number   = f"${kind.prefix}-${DocumentRepository.nextNumber(kind.key)}%06d"
    val header   =
      posting.header(
        request.date,
        JournalRef.option(number),
        request.memo,
        contact.currency,
        rate,
        kind.documentSource,
        Some(id.value),
        Some(by),
        now
      )
    for {
      entry <-
        posting.post(
          header,
          Trade.postingLines(kind, contact.id, lines, controlAccount(kind), taxAccount(kind)),
          chart
        )
      document = Document(
                   id,
                   kind,
                   number,
                   contact.id,
                   request.date,
                   due,
                   contact.currency,
                   rate,
                   request.reference,
                   request.memo,
                   subtotal,
                   tax,
                   PriceMinor.assume(subtotal.plus(tax).value), // checked above: the total is positive
                   entry.lines.head.baseAmountMinor,
                   entry.header.id,
                   None,
                   Some(by),
                   now
                 )
      _  = DocumentRepository.insert(document, lines)
      _ <- moveStock(document, lines, entry, itemMap, chart, by, now)
    } yield DocumentDetails(document, lines, AmountMinor.assume(0L), DocumentStatus.Open)
  }

  /**
    * Bills receive stock at the lines' booked base value; invoices issue it at moving average and
    * post COGS.
    */
  private def moveStock(
      document: Document,
      lines: List[DocumentLine],
      entry: JournalEntry,
      itemMap: Map[ItemId, Item],
      chart: Map[AccountId, Account],
      by: Subject,
      now: Instant
  )(using DbTx): R[Unit] = {
    val stocked = lines.flatMap(l =>
      l.itemId.flatMap(itemMap.get).filter(_.kind == ItemKind.Inventory).map(l -> _)
    )
    if (stocked.isEmpty) unit
    else {
      val stocks = ItemRepository.lockStock(stocked.map(_._2.id))
      document.kind match {
        case DocumentKind.Bill =>
          val bases = Trade.lineBases(entry.lines, lines)
          val _     = stocked.foldLeft(stocks) { case (st, (l, item)) =>
            val value = bases.getOrElse(l.lineNo, 0L)
            val after = st(item.id).add(l.quantity.value, value)
            ItemRepository.move(
              InventoryMove(
                item.id,
                document.date,
                l.quantity.value,
                value,
                JournalSource.Bill,
                document.id.value
              ),
              after
            )
            st.updated(item.id, after)
          }
          unit

        case DocumentKind.Invoice =>
          for {
            issued <- stocked.foldLeftM((stocks, List.empty[(Item, Long)])) {
                        case ((st, acc), (l, item)) =>
                          val stock = st(item.id)
                          val qty   = l.quantity.value
                          if (stock.quantity < qty)
                            Left(LedgerError.InsufficientStock(item.sku, stock.quantity, qty))
                          else {
                            val cost  = stock.costOf(qty)
                            val after = stock.add(-qty, -cost)
                            ItemRepository.move(
                              InventoryMove(
                                item.id,
                                document.date,
                                -qty,
                                -cost,
                                JournalSource.InventoryIssue,
                                document.id.value
                              ),
                              after
                            )
                            Right((st.updated(item.id, after), acc :+ (item -> cost)))
                          }
                      }
            cogs = issued._2.flatMap { (item, cost) =>
                     Ledger.line(item.expenseAccountId, Side.Debit, cost, None).toList ++
                       Ledger
                         .line(
                           item.inventoryAccountId.getOrElse(SystemAccounts.Inventory.id),
                           Side.Credit,
                           cost,
                           None
                         )
                         .toList
                   }
            _ <-
              if (cogs.isEmpty) unit
              else {
                val header = posting.header(
                  document.date,
                  JournalRef.option(document.number),
                  None,
                  base,
                  ExchangeRate.One,
                  JournalSource.InventoryIssue,
                  Some(document.id.value),
                  Some(by),
                  now
                )
                posting.post(header, cogs, chart).void
              }
          } yield ()
      }
    }
  }

  def document(id: DocumentId): UIO[Option[DocumentDetails]] =
    database.runInTransaction {
      DocumentRepository.find(id).map { document =>
        val (paid, _) = DocumentRepository.paid(id)
        DocumentDetails(
          document,
          DocumentRepository.lines(id),
          AmountMinor.assume(paid),
          Trade.status(document, paid)
        )
      }
    }

  def documents(
      kind: DocumentKind,
      from: LocalDate,
      to: LocalDate,
      contactId: Option[ContactId],
      limit: Int
  ): UIO[List[DocumentSummary]] =
    database
      .run(DocumentRepository.list(kind, from, to, contactId, limit))
      .map(_.map { (document, paid) =>
        DocumentSummary(document, AmountMinor.assume(paid), Trade.status(document, paid))
      })

  def voidDocument(id: DocumentId, date: LocalDate, by: Subject): IO[LedgerError, DocumentDetails] =
    Clock.instant.flatMap { now =>
      database.runOrRollback {
        val chart = posting.chart
        for {
          document <- DocumentRepository.findForUpdate(id).toRight(LedgerError.DocumentNotFound(id))
          _        <- document.voidedOn.fold(unit)(on => Left(LedgerError.AlreadyVoided(on)))
          _        <-
            check(!date.isBefore(document.date), LedgerError.VoidBeforeIssue(document.date, date))
          _ <- check(DocumentRepository.paid(id)._1 == 0L, LedgerError.DocumentHasPayments)
          _ <- posting.reverse(document.entryId, date, Some(by), chart, now)
          _ <- document.kind match {
                 case DocumentKind.Invoice =>
                   for {
                     _ <- JournalRepository
                            .bySource(JournalSource.InventoryIssue, document.id.value)
                            .traverse_(e => posting.reverse(e, date, Some(by), chart, now))
                     _ <- restock(document, JournalSource.InventoryIssue, date)
                   } yield ()
                 case DocumentKind.Bill => restock(document, JournalSource.Bill, date)
               }
          _ = DocumentRepository.markVoided(id, date)
          _ = OfficeRepository.addEvent(
                DocumentEvent(
                  id,
                  DocumentEventKind.Voided,
                  FreeText.option(s"voided on $date"),
                  Some(by),
                  now
                )
              )
        } yield DocumentDetails(
          document.copy(voidedOn = Some(date)),
          DocumentRepository.lines(id),
          AmountMinor.assume(0L),
          DocumentStatus.Void
        )
      }
    }

  /**
    * Undoes the stock moves `document` made. A bill's stock must still be on hand at its received
    * value.
    */
  private def restock(
      document: Document,
      source: JournalSource,
      date: LocalDate
  )(using DbTx): R[Unit] = {
    val moves = ItemRepository.movesFor(source, document.id.value)
    if (moves.isEmpty) unit
    else {
      lazy val skus = ItemRepository.list.map(i => i.id -> i.sku).toMap
      moves
        .foldLeftM(ItemRepository.lockStock(moves.map(_.itemId))) { (st, m) =>
          val stock = st(m.itemId)
          val after = stock.add(-m.quantity, -m.valueMinor)
          if (
            after.quantity < 0 || after.valueMinor < 0L || (after.quantity == 0 && after.valueMinor != 0L)
          )
            Left(
              LedgerError.StockAlreadyConsumed(
                skus.getOrElse(m.itemId, Sku.assume("?")),
                stock.quantity,
                m.quantity
              )
            )
          else {
            ItemRepository.move(
              InventoryMove(
                m.itemId,
                date,
                -m.quantity,
                -m.valueMinor,
                JournalSource.Reversal,
                document.id.value
              ),
              after
            )
            Right(st.updated(m.itemId, after))
          }
        }
        .void
    }
  }

  // ---- settlements ----

  def settle(
      kind: DocumentKind,
      request: NewSettlement,
      by: Subject
  ): IO[LedgerError, SettlementDetails] =
    Clock.instant.flatMap { now =>
      database.runOrRollback {
        val chart = posting.chart
        val ids   = request.allocations.map(_.documentId)
        for {
          contact <- contactFor(
                       ContactRepository.find(request.contactId),
                       request.contactId,
                       kind.contactKind
                     )
          _ <- check(request.allocations.nonEmpty, LedgerError.NoLines)
          _ <- ids
                 .diff(ids.distinct)
                 .headOption
                 .map(d => LedgerError.AllocationMismatch(d, "allocated more than once"))
                 .toLeft(())
          account <-
            chart.get(request.accountId).toRight(LedgerError.UnknownAccount(request.accountId))
          _ <- check(
                 account.accountType.isMoney,
                 LedgerError.WrongAccountType(account.code, "cash, bank or credit card")
               )
          rate    <- posting.rate(contact.currency, request.exchangeRate, request.date)
          details <-
            record(
              kind,
              SettlementId.assume(UUID.randomUUID()),
              contact,
              request,
              rate,
              chart,
              by,
              now
            )
          _ = details.allocations.foreach(a =>
                OfficeRepository.addEvent(
                  DocumentEvent(
                    a.documentId,
                    DocumentEventKind.Payment,
                    FreeText.option(s"${details.settlement.number}: ${a.amountMinor.value}"),
                    Some(by),
                    now
                  )
                )
              )
        } yield details
      }
    }

  private def record(
      kind: DocumentKind,
      id: SettlementId,
      contact: Contact,
      request: NewSettlement,
      rate: ExchangeRate,
      chart: Map[AccountId, Account],
      by: Subject,
      now: Instant
  )(using DbTx): R[SettlementDetails] =
    for {
      // Documents are locked in id order, so two settlements of the same documents can't deadlock.
      allocs <- request.allocations
                  .sortBy(_.documentId.value)
                  .traverse(a => allocate(kind, contact, request.date, a))
      number =
        f"${kind.settlementPrefix}-${DocumentRepository.nextNumber(settlementSeries(kind))}%06d"
      total  = allocs.map(_.amountMinor.value: Long).sum
      header =
        posting.header(
          request.date,
          JournalRef.option(number),
          request.memo,
          contact.currency,
          rate,
          kind.settlementSource,
          Some(id.value),
          Some(by),
          now
        )
      lines =
        JournalLine(request.accountId, kind.controlSide, PriceMinor.assume(total), None) ::
          allocs.map(a =>
            JournalLine(
              controlAccount(kind),
              kind.controlSide.opposite,
              a.amountMinor,
              Some(contact.id)
            )
          )
      entry <- posting.post(header, lines, chart)
      booked = allocs.zip(entry.lines.drop(1)).map((a, p) => a.copy(baseMinor = p.baseAmountMinor))
      diff   = booked.map(a => a.baseMinor.minus(a.documentBaseMinor)).total
      fx    <-
        if (diff.isZero) Right(None)
        else {
          val entryHeader = posting.header(
            request.date,
            JournalRef.option(number),
            None,
            base,
            ExchangeRate.One,
            JournalSource.FxRealized,
            Some(id.value),
            Some(by),
            now
          )
          posting
            .post(
              entryHeader,
              Trade.fxLines(
                kind,
                contact.id,
                diff.value,
                controlAccount(kind),
                SystemAccounts.ExchangeGainLoss.id
              ),
              chart
            )
            .map(e => Some(e.header.id))
        }
      settlement = Settlement(
                     id,
                     kind,
                     number,
                     contact.id,
                     request.date,
                     contact.currency,
                     rate,
                     request.accountId,
                     request.reference,
                     request.memo,
                     PriceMinor.assume(total),
                     entry.header.id,
                     fx,
                     None,
                     Some(by),
                     now
                   )
      _ = SettlementRepository.insert(settlement, booked)
    } yield SettlementDetails(settlement, booked)

  /**
    * Locks the document and checks the allocation fits; the base at settlement rate is filled in
    * after posting.
    */
  private def allocate(
      kind: DocumentKind,
      contact: Contact,
      date: LocalDate,
      requested: NewAllocation
  )(using
      DbTx
  ): R[Allocation] =
    for {
      document <- DocumentRepository
                    .findForUpdate(requested.documentId)
                    .toRight(LedgerError.DocumentNotFound(requested.documentId))
      _ <- check(
             document.kind == kind && document.contactId == contact.id,
             LedgerError.AllocationMismatch(document.id, s"not a ${kind.key} of this contact")
           )
      _ <- check(
             document.voidedOn.isEmpty,
             LedgerError.AllocationMismatch(document.id, "document is void")
           )
      _ <- check(
             !date.isBefore(document.date),
             LedgerError.AllocationMismatch(document.id, "settlement predates the document")
           )
      (paid, paidBase) = DocumentRepository.paid(document.id)
      open             = document.totalMinor.value - paid
      _               <- check(
             requested.amountMinor.value <= open,
             LedgerError.OverAllocation(document.id, open, requested.amountMinor.value)
           )
    } yield Allocation(
      document.id,
      requested.amountMinor,
      AmountMinor.assume(0L),
      AmountMinor.assume(Trade.documentBase(document, paid, paidBase, requested.amountMinor.value))
    )

  def settlement(id: SettlementId): UIO[Option[SettlementDetails]] =
    database.runInTransaction(SettlementRepository.find(id))

  def settlements(
      kind: DocumentKind,
      from: LocalDate,
      to: LocalDate,
      limit: Int
  ): UIO[List[Settlement]] =
    database.run(SettlementRepository.list(kind, from, to, limit))

  def voidSettlement(
      id: SettlementId,
      date: LocalDate,
      by: Subject
  ): IO[LedgerError, SettlementDetails] =
    Clock.instant.flatMap { now =>
      database.runOrRollback {
        val chart = posting.chart
        for {
          details <-
            SettlementRepository.findForUpdate(id).toRight(LedgerError.SettlementNotFound(id))
          settlement = details.settlement
          _         <- settlement.voidedOn.fold(unit)(on => Left(LedgerError.AlreadyVoided(on)))
          _         <- check(
                 !date.isBefore(settlement.date),
                 LedgerError.VoidBeforeIssue(settlement.date, date)
               )
          _ <- posting.reverse(settlement.entryId, date, Some(by), chart, now)
          _ <- settlement.fxEntryId.traverse_(e => posting.reverse(e, date, Some(by), chart, now))
          _  = SettlementRepository.markVoided(id, date)
        } yield details.copy(settlement = settlement.copy(voidedOn = Some(date)))
      }
    }

  // ---- inventory adjustments ----

  def adjustStock(request: NewAdjustment, by: Subject): IO[LedgerError, InventoryAdjustment] =
    Clock.instant.flatMap { now =>
      database.runOrRollback {
        for {
          item <-
            ItemRepository.list
              .find(_.id == request.itemId)
              .toRight(LedgerError.UnknownItem(request.itemId))
          _          <- check(item.active, LedgerError.InactiveItem(item.sku))
          _          <- check(item.kind == ItemKind.Inventory, LedgerError.NotAnInventoryItem(item.sku))
          _          <- check(request.quantity != 0, LedgerError.ZeroTotal)
          adjustment <-
            adjust(item, AdjustmentId.assume(UUID.randomUUID()), request, posting.chart, by, now)
        } yield adjustment
      }
    }

  private def adjust(
      item: Item,
      id: AdjustmentId,
      request: NewAdjustment,
      chart: Map[AccountId, Account],
      by: Subject,
      now: Instant
  )(using
      DbTx
  ): R[InventoryAdjustment] = {
    val stock = ItemRepository.lockStock(List(item.id))(item.id)
    for {
      value <-
        if (request.quantity > 0)
          request.valueMinor
            .map(v => v.value: Long)
            .orElse(item.costPriceMinor.map(c => Trade.lineAmount(request.quantity, c.value)))
            .toRight(LedgerError.LinePriceRequired(1))
        else if (stock.quantity < -request.quantity)
          Left(LedgerError.InsufficientStock(item.sku, stock.quantity, -request.quantity))
        else Right(-stock.costOf(-request.quantity))
      offsetAccountId = request.accountId.getOrElse(SystemAccounts.InventoryAdjustments.id)
      lines           = Ledger
                .line(
                  item.inventoryAccountId.getOrElse(SystemAccounts.Inventory.id),
                  Side.Debit,
                  value,
                  None
                )
                .toList ++
                Ledger.line(offsetAccountId, Side.Credit, value, None).toList
      header = posting.header(
                 request.date,
                 None,
                 Some(request.reason),
                 base,
                 ExchangeRate.One,
                 JournalSource.InventoryAdjustment,
                 Some(id.value),
                 Some(by),
                 now
               )
      entry <- posting.post(header, lines, chart)
      _      = ItemRepository.move(
            InventoryMove(
              item.id,
              request.date,
              request.quantity,
              value,
              JournalSource.InventoryAdjustment,
              id.value
            ),
            stock.add(request.quantity, value)
          )
      adjustment = InventoryAdjustment(
                     id,
                     item.id,
                     request.date,
                     request.quantity,
                     value,
                     offsetAccountId,
                     request.reason,
                     entry.header.id,
                     Some(by),
                     now
                   )
      _ = ItemRepository.insertAdjustment(adjustment)
    } yield adjustment
  }

  def adjustments(limit: Int): UIO[List[InventoryAdjustment]] =
    database.run(ItemRepository.adjustments(limit))

  // ---- reports ----

  def aging(kind: DocumentKind, asOf: LocalDate): UIO[TradeReports.Aging] =
    database.runInTransaction(
      TradeReports.aging(
        kind,
        asOf,
        base,
        ContactRepository.list(Some(kind.contactKind)),
        DocumentRepository.openItems(kind, asOf)
      )
    )

  def salesTax(from: LocalDate, to: LocalDate): IO[LedgerError, TradeReports.SalesTax] =
    ZIO.fromEither(period(from, to)) *>
      database.runInTransaction(
        TradeReports.salesTax(
          from,
          to,
          base,
          TaxRateRepository.list,
          DocumentRepository.taxActivity(from, to)
        )
      )

  def inventoryValuation(asOf: LocalDate): UIO[TradeReports.InventoryValuation] =
    database.runInTransaction(
      TradeReports.inventoryValuation(
        asOf,
        base,
        ItemRepository.list,
        ItemRepository.valuation(asOf)
      )
    )

}

object TradeService {

  export TradeApi.*
}
