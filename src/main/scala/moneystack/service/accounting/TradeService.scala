package moneystack.service.accounting

import java.time.{Instant, LocalDate}
import java.util.UUID

import zio.*

import moneystack.http.request.accounting.{
  CreateAdjustmentRequest,
  CreateSettlementRequest,
  NewAllocation,
  SaveDocumentRequest
}
import moneystack.http.response.accounting.DocumentSummary
import moneystack.model.accounting.*
import moneystack.model.error.LedgerError
import moneystack.model.money.{AmountMinor, PriceMinor}
import moneystack.model.FreeText
import moneystack.repository.accounting.{
  ContactRepository,
  DocumentRepository,
  ItemRepository,
  JournalRepository,
  SettlementRepository,
  TaxRateRepository,
  WorkflowRepository
}
import moneystack.repository.UserDatabase
import resourceserver.model.jose.Subject
import cats.syntax.all.*
import com.augustnagro.magnum.DbTx
import AccountingChecks.*

/**
  * Invoices and bills, receipts and bill payments, and the inventory they move. Each operation runs
  * in one transaction: the document, its journal entries, its stock moves and its history event are
  * written together or not at all.
  */
final class TradeService(database: UserDatabase, posting: PostingService) {

  private val base = posting.baseCurrency

  // ---- documents ----

  def createDocument(
      documentKind: DocumentKind,
      saveDocumentRequest: SaveDocumentRequest,
      by: Subject
  ): IO[LedgerError, DocumentDetails] =
    Clock.instant.flatMap(now =>
      database.transactOrRollbackWithoutUser(
        createDocumentInTransaction(documentKind, saveDocumentRequest, by, now)
      )
    )

  /**
    * Issues a document inside the caller's transaction, with its Issued event.
    */
  def createDocumentInTransaction(
      documentKind: DocumentKind,
      saveDocumentRequest: SaveDocumentRequest,
      by: Subject,
      now: Instant
  )(using
      DbTx
  ): LedgerResult[DocumentDetails] = {
    val itemMap = ItemRepository.list.map(i => i.id -> i).toMap
    val due     = saveDocumentRequest.dueDate.getOrElse(saveDocumentRequest.date.plusDays(30))
    for {
      contact <-
        Trade.contactFor(
          ContactRepository.find(saveDocumentRequest.contactId),
          saveDocumentRequest.contactId,
          documentKind.contactKind
        )
      _ <- check(saveDocumentRequest.lines.nonEmpty, LedgerError.NoLines)
      _ <- check(
             !due.isBefore(saveDocumentRequest.date),
             LedgerError.DueBeforeIssue(saveDocumentRequest.date, due)
           )
      documentLines <-
        DocumentLines.resolve(
          documentKind,
          saveDocumentRequest.lines,
          itemMap,
          TaxRateRepository.list.map(r => r.id -> r).toMap
        )
      _ <- check(
             documentLines.map(l => l.amountMinor.plus(l.taxMinor)).total.isPositive,
             LedgerError.ZeroTotal
           )
      exchangeRate <-
        posting.rate(contact.currency, saveDocumentRequest.exchangeRate, saveDocumentRequest.date)
      documentDetails <- issue(
                           documentKind,
                           DocumentId.assume(UUID.randomUUID()),
                           contact,
                           saveDocumentRequest,
                           due,
                           exchangeRate,
                           documentLines,
                           itemMap,
                           posting.chart,
                           by,
                           now
                         )
      _ =
        WorkflowRepository.addEvent(
          DocumentEvent(documentDetails.document.id, DocumentEventKind.Issued, None, Some(by), now)
        )
    } yield documentDetails
  }

  private def issue(
      documentKind: DocumentKind,
      documentId: DocumentId,
      contact: Contact,
      saveDocumentRequest: SaveDocumentRequest,
      due: LocalDate,
      exchangeRate: ExchangeRate,
      documentLines: List[DocumentLine],
      itemMap: Map[ItemId, Item],
      chart: Map[LedgerAccountId, LedgerAccount],
      by: Subject,
      now: Instant
  )(using DbTx): LedgerResult[DocumentDetails] = {
    val subtotal = documentLines.map(_.amountMinor).total
    val taxMinor = documentLines.map(_.taxMinor).total
    val number   = f"${documentKind.prefix}-${DocumentRepository.nextNumber(documentKind.key)}%06d"
    val header   =
      posting.header(
        saveDocumentRequest.date,
        JournalRef.option(number),
        saveDocumentRequest.memo,
        contact.currency,
        exchangeRate,
        documentKind.documentSource,
        Some(documentId.value),
        Some(by),
        now
      )
    for {
      journalEntry <-
        posting.post(
          header,
          Trade.postingLines(
            documentKind,
            contact.id,
            documentLines,
            Trade.controlAccount(documentKind),
            Trade.taxAccount(documentKind)
          ),
          chart
        )
      document = Document(
                   documentId,
                   documentKind,
                   number,
                   contact.id,
                   saveDocumentRequest.date,
                   due,
                   contact.currency,
                   exchangeRate,
                   saveDocumentRequest.reference,
                   saveDocumentRequest.memo,
                   subtotal,
                   taxMinor,
                   PriceMinor.assume(subtotal.plus(taxMinor).value), // checked above: the total is positive
                   journalEntry.lines.head.baseAmountMinor,
                   journalEntry.header.id,
                   None,
                   Some(by),
                   now
                 )
      savedDocument = DocumentRepository.insert(document, documentLines)
      _            <- moveStock(document, documentLines, journalEntry, itemMap, chart, by, now)
    } yield DocumentDetails(
      savedDocument,
      documentLines,
      AmountMinor.assume(0L),
      DocumentStatus.Open
    )
  }

  /**
    * Bills receive stock at the lines' booked base value; invoices issue it at moving average and
    * post COGS.
    */
  private def moveStock(
      document: Document,
      documentLines: List[DocumentLine],
      journalEntry: JournalEntry,
      itemMap: Map[ItemId, Item],
      chart: Map[LedgerAccountId, LedgerAccount],
      by: Subject,
      now: Instant
  )(using DbTx): LedgerResult[Unit] = {
    val stocked = documentLines.flatMap(l =>
      l.itemId.flatMap(itemMap.get).filter(_.kind == ItemKind.Inventory).map(l -> _)
    )
    if (stocked.isEmpty) unit
    else {
      val stocks = ItemRepository.lockStock(stocked.map((_, item) => item.id))
      document.kind match {
        case DocumentKind.Bill =>
          val baseAmountsByLine = Trade.lineBases(journalEntry.lines, documentLines)
          val _                 = stocked.foldLeft(stocks) { case (stockByItem, (documentLine, item)) =>
            val lineValueBase = baseAmountsByLine.getOrElse(documentLine.lineNo, 0L)
            val afterStock    = stockByItem(item.id).add(documentLine.quantity.value, lineValueBase)
            ItemRepository.move(
              InventoryMove(
                item.id,
                document.date,
                documentLine.quantity.value,
                lineValueBase,
                JournalSource.Bill,
                document.id.value
              ),
              afterStock
            )
            stockByItem.updated(item.id, afterStock)
          }
          unit

        case DocumentKind.Invoice =>
          for {
            (_, issuedCosts) <- stocked.foldLeftM((stocks, List.empty[(Item, Long)])) {
                                  case ((stockByItem, costsSoFar), (documentLine, item)) =>
                                    val stock    = stockByItem(item.id)
                                    val quantity = documentLine.quantity.value
                                    if (stock.quantity < quantity)
                                      Left(
                                        LedgerError
                                          .InsufficientStock(item.sku, stock.quantity, quantity)
                                      )
                                    else {
                                      val cost       = stock.costOf(quantity)
                                      val afterStock = stock.add(-quantity, -cost)
                                      ItemRepository.move(
                                        InventoryMove(
                                          item.id,
                                          document.date,
                                          -quantity,
                                          -cost,
                                          JournalSource.InventoryIssue,
                                          document.id.value
                                        ),
                                        afterStock
                                      )
                                      Right(
                                        (
                                          stockByItem.updated(item.id, afterStock),
                                          costsSoFar :+ (item -> cost)
                                        )
                                      )
                                    }
                                }
            costOfGoodsSoldLines =
              issuedCosts.flatMap { (item, cost) =>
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
              if (costOfGoodsSoldLines.isEmpty) unit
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
                posting.post(header, costOfGoodsSoldLines, chart).void
              }
          } yield ()
      }
    }
  }

  def document(documentId: DocumentId): UIO[Option[DocumentDetails]] =
    database.transactWithoutUser {
      DocumentRepository.find(documentId).map { document =>
        val (paid, _) = DocumentRepository.paid(documentId)
        DocumentDetails(
          document,
          DocumentRepository.lines(documentId),
          AmountMinor.assume(paid),
          Trade.status(document, paid)
        )
      }
    }

  def documents(
      documentKind: DocumentKind,
      from: LocalDate,
      to: LocalDate,
      contactId: Option[ContactId],
      limit: Int
  ): UIO[List[DocumentSummary]] =
    database
      .connectWithoutUser(DocumentRepository.list(documentKind, from, to, contactId, limit))
      .map(_.map { (document, paid) =>
        DocumentSummary(document, AmountMinor.assume(paid), Trade.status(document, paid))
      })

  def voidDocument(
      documentId: DocumentId,
      date: LocalDate,
      by: Subject
  ): IO[LedgerError, DocumentDetails] =
    Clock.instant.flatMap { now =>
      database.transactOrRollbackWithoutUser {
        val chart = posting.chart
        for {
          document <- DocumentRepository
                        .findForUpdate(documentId)
                        .toRight(LedgerError.DocumentNotFound(documentId))
          _ <- document.voidedOn.fold(unit)(on => Left(LedgerError.AlreadyVoided(on)))
          _ <-
            check(!date.isBefore(document.date), LedgerError.VoidBeforeIssue(document.date, date))
          _ <- check(
                 DocumentRepository.paid(documentId).amountMinor == 0L,
                 LedgerError.DocumentHasPayments
               )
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
          _ = DocumentRepository.markVoided(documentId, date)
          _ = WorkflowRepository.addEvent(
                DocumentEvent(
                  documentId,
                  DocumentEventKind.Voided,
                  FreeText.option(s"voided on $date"),
                  Some(by),
                  now
                )
              )
        } yield DocumentDetails(
          document.copy(voidedOn = Some(date)),
          DocumentRepository.lines(documentId),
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
      journalSource: JournalSource,
      date: LocalDate
  )(using DbTx): LedgerResult[Unit] = {
    val moves = ItemRepository.movesFor(journalSource, document.id.value)
    if (moves.isEmpty) unit
    else {
      lazy val skus = ItemRepository.list.map(i => i.id -> i.sku).toMap
      moves
        .foldLeftM(ItemRepository.lockStock(moves.map(_.itemId))) { (st, m) =>
          val stock      = st(m.itemId)
          val afterStock = stock.add(-m.quantity, -m.valueMinor)
          if (
            afterStock.quantity < 0 || afterStock.valueMinor < 0L || (afterStock.quantity == 0 && afterStock.valueMinor != 0L)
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
              afterStock
            )
            Right(st.updated(m.itemId, afterStock))
          }
        }
        .void
    }
  }

  // ---- settlements ----

  def settle(
      documentKind: DocumentKind,
      createSettlementRequest: CreateSettlementRequest,
      by: Subject
  ): IO[LedgerError, SettlementDetails] =
    Clock.instant.flatMap { now =>
      database.transactOrRollbackWithoutUser {
        val chart = posting.chart
        val ids   = createSettlementRequest.allocations.map(_.documentId)
        for {
          contact <- Trade.contactFor(
                       ContactRepository.find(createSettlementRequest.contactId),
                       createSettlementRequest.contactId,
                       documentKind.contactKind
                     )
          _ <- check(createSettlementRequest.allocations.nonEmpty, LedgerError.NoLines)
          _ <- ids
                 .diff(ids.distinct)
                 .headOption
                 .map(d => LedgerError.AllocationMismatch(d, "allocated more than once"))
                 .toLeft(())
          ledgerAccount <-
            chart
              .get(createSettlementRequest.accountId)
              .toRight(LedgerError.UnknownAccount(createSettlementRequest.accountId))
          _ <- check(
                 ledgerAccount.accountType.isMoney,
                 LedgerError.WrongAccountType(ledgerAccount.code, "cash, bank or credit card")
               )
          exchangeRate <-
            posting.rate(
              contact.currency,
              createSettlementRequest.exchangeRate,
              createSettlementRequest.date
            )
          details <-
            recordSettlement(
              documentKind,
              SettlementId.assume(UUID.randomUUID()),
              contact,
              createSettlementRequest,
              exchangeRate,
              chart,
              by,
              now
            )
          _ = details.allocations.foreach(a =>
                WorkflowRepository.addEvent(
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

  private def recordSettlement(
      documentKind: DocumentKind,
      settlementId: SettlementId,
      contact: Contact,
      createSettlementRequest: CreateSettlementRequest,
      exchangeRate: ExchangeRate,
      chart: Map[LedgerAccountId, LedgerAccount],
      by: Subject,
      now: Instant
  )(using DbTx): LedgerResult[SettlementDetails] =
    for {
      // Documents are locked in id order, so two settlements of the same documents can't deadlock.
      allocs <- createSettlementRequest.allocations
                  .sortBy(_.documentId.value)
                  .traverse(a => allocate(documentKind, contact, createSettlementRequest.date, a))
      number =
        f"${documentKind.settlementPrefix}-${DocumentRepository.nextNumber(Trade.settlementSeries(documentKind))}%06d"
      total  = allocs.map(_.amountMinor.value: Long).sum
      header =
        posting.header(
          createSettlementRequest.date,
          JournalRef.option(number),
          createSettlementRequest.memo,
          contact.currency,
          exchangeRate,
          documentKind.settlementSource,
          Some(settlementId.value),
          Some(by),
          now
        )
      journalLines =
        JournalLine(
          createSettlementRequest.accountId,
          documentKind.controlSide,
          PriceMinor.assume(total),
          None
        ) ::
          allocs.map(a =>
            JournalLine(
              Trade.controlAccount(documentKind),
              documentKind.controlSide.opposite,
              a.amountMinor,
              Some(contact.id)
            )
          )
      journalEntry     <- posting.post(header, journalLines, chart)
      bookedAllocations =
        allocs.zip(journalEntry.lines.drop(1)).map((a, p) => a.copy(baseMinor = p.baseAmountMinor))
      diff = bookedAllocations.map(a => a.baseMinor.minus(a.documentBaseMinor)).total
      fx  <-
        if (diff.isZero) Right(None)
        else {
          val entryHeader = posting.header(
            createSettlementRequest.date,
            JournalRef.option(number),
            None,
            base,
            ExchangeRate.One,
            JournalSource.FxRealized,
            Some(settlementId.value),
            Some(by),
            now
          )
          posting
            .post(
              entryHeader,
              Trade.fxLines(
                documentKind,
                contact.id,
                diff.value,
                Trade.controlAccount(documentKind),
                SystemAccounts.ExchangeGainLoss.id
              ),
              chart
            )
            .map(e => Some(e.header.id))
        }
      settlement = Settlement(
                     settlementId,
                     documentKind,
                     number,
                     contact.id,
                     createSettlementRequest.date,
                     contact.currency,
                     exchangeRate,
                     createSettlementRequest.accountId,
                     createSettlementRequest.reference,
                     createSettlementRequest.memo,
                     PriceMinor.assume(total),
                     journalEntry.header.id,
                     fx,
                     None,
                     Some(by),
                     now
                   )
      savedSettlement = SettlementRepository.insert(settlement, bookedAllocations)
    } yield SettlementDetails(savedSettlement, bookedAllocations)

  /**
    * Locks the document and checks the allocation fits; the base at settlement rate is filled in
    * after posting.
    */
  private def allocate(
      documentKind: DocumentKind,
      contact: Contact,
      date: LocalDate,
      requested: NewAllocation
  )(using
      DbTx
  ): LedgerResult[Allocation] =
    for {
      document <- DocumentRepository
                    .findForUpdate(requested.documentId)
                    .toRight(LedgerError.DocumentNotFound(requested.documentId))
      _ <- check(
             document.kind == documentKind && document.contactId == contact.id,
             LedgerError.AllocationMismatch(
               document.id,
               s"not a ${documentKind.key} of this contact"
             )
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

  def settlement(settlementId: SettlementId): UIO[Option[SettlementDetails]] =
    database.transactWithoutUser(SettlementRepository.find(settlementId))

  def settlements(
      documentKind: DocumentKind,
      from: LocalDate,
      to: LocalDate,
      limit: Int
  ): UIO[List[Settlement]] =
    database.connectWithoutUser(SettlementRepository.list(documentKind, from, to, limit))

  def voidSettlement(
      settlementId: SettlementId,
      date: LocalDate,
      by: Subject
  ): IO[LedgerError, SettlementDetails] =
    Clock.instant.flatMap { now =>
      database.transactOrRollbackWithoutUser {
        val chart = posting.chart
        for {
          details <-
            SettlementRepository
              .findForUpdate(settlementId)
              .toRight(LedgerError.SettlementNotFound(settlementId))
          settlement = details.settlement
          _         <- settlement.voidedOn.fold(unit)(on => Left(LedgerError.AlreadyVoided(on)))
          _         <- check(
                 !date.isBefore(settlement.date),
                 LedgerError.VoidBeforeIssue(settlement.date, date)
               )
          _ <- posting.reverse(settlement.entryId, date, Some(by), chart, now)
          _ <- settlement.fxEntryId.traverse_(e => posting.reverse(e, date, Some(by), chart, now))
          _  = SettlementRepository.markVoided(settlementId, date)
        } yield details.copy(settlement = settlement.copy(voidedOn = Some(date)))
      }
    }

  // ---- inventory adjustments ----

  def adjustStock(
      createAdjustmentRequest: CreateAdjustmentRequest,
      by: Subject
  ): IO[LedgerError, InventoryAdjustment] =
    Clock.instant.flatMap { now =>
      database.transactOrRollbackWithoutUser {
        for {
          item <-
            ItemRepository.list
              .find(_.id == createAdjustmentRequest.itemId)
              .toRight(LedgerError.UnknownItem(createAdjustmentRequest.itemId))
          _          <- check(item.active, LedgerError.InactiveItem(item.sku))
          _          <- check(item.kind == ItemKind.Inventory, LedgerError.NotAnInventoryItem(item.sku))
          _          <- check(createAdjustmentRequest.quantity != 0, LedgerError.ZeroTotal)
          adjustment <-
            adjust(
              item,
              AdjustmentId.assume(UUID.randomUUID()),
              createAdjustmentRequest,
              posting.chart,
              by,
              now
            )
        } yield adjustment
      }
    }

  private def adjust(
      item: Item,
      adjustmentId: AdjustmentId,
      createAdjustmentRequest: CreateAdjustmentRequest,
      chart: Map[LedgerAccountId, LedgerAccount],
      by: Subject,
      now: Instant
  )(using
      DbTx
  ): LedgerResult[InventoryAdjustment] = {
    val stock = ItemRepository.lockStock(List(item.id))(item.id)
    for {
      value <-
        if (createAdjustmentRequest.quantity > 0)
          createAdjustmentRequest.valueMinor
            .map(v => v.value: Long)
            .orElse(
              item.costPriceMinor
                .map(c => Trade.lineAmount(createAdjustmentRequest.quantity, c.value))
            )
            .toRight(LedgerError.LinePriceRequired(1))
        else if (stock.quantity < -createAdjustmentRequest.quantity)
          Left(
            LedgerError
              .InsufficientStock(item.sku, stock.quantity, -createAdjustmentRequest.quantity)
          )
        else Right(-stock.costOf(-createAdjustmentRequest.quantity))
      offsetAccountId =
        createAdjustmentRequest.accountId.getOrElse(SystemAccounts.InventoryAdjustments.id)
      journalLines = Ledger
                       .line(
                         item.inventoryAccountId.getOrElse(SystemAccounts.Inventory.id),
                         Side.Debit,
                         value,
                         None
                       )
                       .toList ++
                       Ledger.line(offsetAccountId, Side.Credit, value, None).toList
      header = posting.header(
                 createAdjustmentRequest.date,
                 None,
                 Some(createAdjustmentRequest.reason),
                 base,
                 ExchangeRate.One,
                 JournalSource.InventoryAdjustment,
                 Some(adjustmentId.value),
                 Some(by),
                 now
               )
      journalEntry <- posting.post(header, journalLines, chart)
      _             = ItemRepository.move(
            InventoryMove(
              item.id,
              createAdjustmentRequest.date,
              createAdjustmentRequest.quantity,
              value,
              JournalSource.InventoryAdjustment,
              adjustmentId.value
            ),
            stock.add(createAdjustmentRequest.quantity, value)
          )
      adjustment = InventoryAdjustment(
                     adjustmentId,
                     item.id,
                     createAdjustmentRequest.date,
                     createAdjustmentRequest.quantity,
                     value,
                     offsetAccountId,
                     createAdjustmentRequest.reason,
                     journalEntry.header.id,
                     Some(by),
                     now
                   )
      savedAdjustment = ItemRepository.insertAdjustment(adjustment)
    } yield savedAdjustment
  }

  def adjustments(limit: Int): UIO[List[InventoryAdjustment]] =
    database.connectWithoutUser(ItemRepository.adjustments(limit))

  // ---- reports ----

  def aging(documentKind: DocumentKind, asOf: LocalDate): UIO[Aging] =
    database.transactWithoutUser(
      TradeReports.aging(
        documentKind,
        asOf,
        base,
        ContactRepository.list(Some(documentKind.contactKind)),
        DocumentRepository.openItems(documentKind, asOf)
      )
    )

  def salesTax(from: LocalDate, to: LocalDate): IO[LedgerError, SalesTax] =
    ZIO.fromEither(checkPeriod(from, to)) *>
      database.transactWithoutUser(
        TradeReports.salesTax(
          from,
          to,
          base,
          TaxRateRepository.list,
          DocumentRepository.taxActivity(from, to)
        )
      )

  def inventoryValuation(asOf: LocalDate): UIO[InventoryValuation] =
    database.transactWithoutUser(
      TradeReports.inventoryValuation(
        asOf,
        base,
        ItemRepository.list,
        ItemRepository.valuation(asOf)
      )
    )

}
