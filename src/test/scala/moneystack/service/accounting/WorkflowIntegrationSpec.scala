package moneystack.service.accounting

import java.time.LocalDate
import java.util.UUID

import zio.*
import zio.test.*

import moneystack.http.request.accounting.{
  CreateContactRequest,
  CreateLedgerAccountRequest,
  CreateMovementRequest,
  CreateReconciliationRequest,
  CreateRecurringDocumentRequest,
  CreateTransferRequest,
  NewLine,
  SaveDocumentRequest
}
import moneystack.model.{FreeText, Frequency, Title}
import moneystack.model.accounting.*
import moneystack.model.error.LedgerError
import moneystack.model.money.{CurrencyCode, PriceMinor, Quantity}
import moneystack.testkit.{AccountingServices, JavaTimeEquality, TestServices}
import resourceserver.model.jose.Subject

/**
  * Drafts, recurring documents, cash movements and reconciliation over Postgres.
  */
object WorkflowIntegrationSpec extends ZIOSpecDefault with JavaTimeEquality {

  private def date(month: Int, day: Int) = LocalDate.of(2026, month, day)
  private val accountant                 = Subject.assume(UUID.randomUUID().toString)

  private val books = ZIO.service[AccountingServices]

  private def customer(name: Title) =
    books.flatMap(
      _.catalog.createContact(
        CreateContactRequest(ContactKind.Customer, name, None, Some(CurrencyCode.USD))
      )
    )

  private def consulting(
      contact: Contact,
      date: LocalDate,
      due: Option[LocalDate] = None,
      amount: Long = 50_000
  ) =
    SaveDocumentRequest(
      contact.id,
      date,
      due,
      None,
      None,
      None,
      List(
        NewLine(
          None,
          Some(FreeText("Consulting")),
          Quantity.assume(BigDecimal(1)),
          Some(PriceMinor.assume(amount)),
          Some(SystemAccounts.Sales.id),
          None
        )
      )
    )

  private def events(documentId: DocumentId) =
    books.flatMap(_.workflow.history(documentId)).map(_.map(_.kind))

  private def retainer(contact: Contact) =
    CreateRecurringDocumentRequest(
      Frequency.Monthly,
      None,
      None,
      Some(4),
      consulting(contact, date(1, 31), Some(date(2, 14)), 20_000)
    )

  def spec = suite("accounting workflow, over Postgres")(
    test("drafts post nothing until issued; issuing numbers the document and starts its history") {
      for {
        accountingServices <- books
        acme               <- customer(Title("Acme Drafts"))
        vendor             <- accountingServices.catalog.createContact(
                    CreateContactRequest(ContactKind.Vendor, Title("Wrong side"), None, None)
                  )
        beforeTrialBalance <- accountingServices.ledger.trialBalance(date(12, 31))
        savedDraftView     <-
          accountingServices.workflow
            .saveDraft(DocumentKind.Invoice, None, consulting(acme, date(1, 5)), accountant)
        edited <- accountingServices.workflow.saveDraft(
                    DocumentKind.Invoice,
                    Some(savedDraftView.draft.id),
                    consulting(acme, date(1, 6), amount = 70_000),
                    accountant
                  )
        wrong <-
          accountingServices.workflow
            .saveDraft(DocumentKind.Invoice, None, consulting(vendor, date(1, 6)), accountant)
            .flip
        draftResponses      <- accountingServices.workflow.drafts(DocumentKind.Invoice)
        afterTrialBalance   <- accountingServices.ledger.trialBalance(date(12, 31))
        issued              <- accountingServices.workflow.issueDraft(savedDraftView.draft.id, accountant)
        repeatedLedgerError <-
          accountingServices.workflow.issueDraft(savedDraftView.draft.id, accountant).flip
        _ <-
          accountingServices.workflow
            .markSent(issued.document.id, Some(FreeText("emailed to ap@acme")), accountant)
        hist                <- events(issued.document.id)
        remainingDraftViews <- accountingServices.workflow.drafts(DocumentKind.Invoice)
      } yield assertTrue(
        edited.draft.id == savedDraftView.draft.id,
        wrong == LedgerError.ContactKindMismatch(vendor.id, "customer"),
        draftResponses.map(_.document.lines.head.unitPriceMinor.map(p => p.value: Long)) == List(
          Some(70_000L)
        ),
        afterTrialBalance.totalDebitMinor == beforeTrialBalance.totalDebitMinor, // a draft posts nothing
        (issued.document.totalMinor.value: Long) == 70_000L,
        issued.document.number.startsWith("INV-"),
        repeatedLedgerError == LedgerError.DraftNotFound(savedDraftView.draft.id),
        hist == List(DocumentEventKind.Issued, DocumentEventKind.Sent),
        remainingDraftViews.isEmpty
      )
    },
    test("recurring invoices issue each due occurrence once, keeping payment terms") {
      for {
        accountingServices           <- books
        club                         <- customer(Title("Monthly Retainer Ltd"))
        createdRecurringDocumentView <-
          accountingServices.workflow
            .createRecurringDocument(DocumentKind.Invoice, retainer(club), accountant)
        firstRunReport    <- accountingServices.workflow.runRecurringDocuments(date(3, 31), accountant)
        repeatedRunReport <-
          accountingServices.workflow.runRecurringDocuments(date(3, 31), accountant)
        laterRunReport <-
          accountingServices.workflow.runRecurringDocuments(date(12, 31), accountant)
        documents <-
          ZIO.foreach(firstRunReport.issued)(id =>
            accountingServices.trade.document(id).someOrFailException.map(_.document)
          )
        view <-
          accountingServices.workflow.recurringDocuments.map(
            _.find(_.recurringDocument.id == createdRecurringDocumentView.recurringDocument.id)
          )
        _     <- accountingServices.trade.voidDocument(firstRunReport.issued(1), date(3, 1), accountant)
        voidH <- events(firstRunReport.issued(1))
      } yield assertTrue(
        documents.map(x => (x.date, x.dueDate)) == List(
          date(1, 31) -> date(2, 14),
          date(2, 28) -> date(3, 14),
          date(3, 31) -> date(4, 14)
        ),
        repeatedRunReport.issued.isEmpty,
        laterRunReport.issued.size == 1, // at most four occurrences
        view.exists(_.nextDue.isEmpty),
        voidH == List(DocumentEventKind.Issued, DocumentEventKind.Voided)
      )
    },
    test("refused: runs of the same template at once issue each occurrence once") {
      for {
        accountingServices <- books
        club               <- customer(Title("Raced Retainer"))
        _                  <- accountingServices.workflow.createRecurringDocument(
               DocumentKind.Invoice,
               retainer(club),
               accountant
             )
        reports <-
          ZIO.foreachPar(1 to 6)(_ =>
            accountingServices.workflow.runRecurringDocuments(date(3, 31), accountant)
          )
        listedDocumentSummaries <- accountingServices.trade.documents(
                                     DocumentKind.Invoice,
                                     date(1, 1),
                                     date(12, 31),
                                     Some(club.id),
                                     100
                                   )
      } yield assertTrue(
        reports.flatMap(_.issued).size == 3,
        reports.forall(_.failed.isEmpty),
        listedDocumentSummaries.size == 3,
        listedDocumentSummaries.map(_.document.number).sorted == List(
          "INV-000001",
          "INV-000002",
          "INV-000003"
        )
      )
    },
    test("reconciliation ticks lines off against the statement, then carries the balance forward") {
      for {
        accountingServices <- books
        bank               <-
          accountingServices.ledger.createLedgerAccount(
            CreateLedgerAccountRequest(
              AccountCode("1050"),
              Title("Reconciled bank"),
              AccountType.Bank,
              None,
              None
            )
          )
        move = (amount: Long, date: LocalDate, inbound: Boolean) => {
                 val createMovementRequest = CreateMovementRequest(
                   bank.id,
                   if (inbound) SystemAccounts.Sales.id else SystemAccounts.GeneralExpenses.id,
                   PriceMinor.assume(amount),
                   date,
                   None,
                   None,
                   None,
                   None,
                   None
                 )
                 if (inbound) accountingServices.cash.moneyIn(createMovementRequest, accountant)
                 else accountingServices.cash.moneyOut(createMovementRequest, accountant)
               }
        mayIncome  <- move(50_000, date(5, 5), true)
        mayExpense <- move(12_000, date(5, 10), false)
        juneIncome <- move(3_000, date(6, 2), true)
        may        <- accountingServices.cash.startReconciliation(
                 CreateReconciliationRequest(bank.id, date(5, 1), date(5, 31), 38_000),
                 accountant
               )
        stillOpen <- accountingServices.cash
                       .startReconciliation(
                         CreateReconciliationRequest(bank.id, date(6, 1), date(6, 30), 0),
                         accountant
                       )
                       .flip
        partReconciliationView <- accountingServices.cash.setCleared(
                                    may.reconciliation.id,
                                    List(mayIncome.header.id -> 1),
                                    cleared = true
                                  )
        unbal <- accountingServices.cash.closeReconciliation(may.reconciliation.id).flip
        notOn <-
          accountingServices.cash
            .setCleared(may.reconciliation.id, List(juneIncome.header.id -> 1), cleared = true)
            .flip
        _ <- accountingServices.cash.setCleared(
               may.reconciliation.id,
               List(mayExpense.header.id -> 2),
               cleared = true
             )
        finishedReconciliationView <-
          accountingServices.cash.closeReconciliation(may.reconciliation.id)
        closed <-
          accountingServices.cash
            .setCleared(may.reconciliation.id, List(mayExpense.header.id -> 2), cleared = false)
            .flip
        overlap <- accountingServices.cash
                     .startReconciliation(
                       CreateReconciliationRequest(bank.id, date(5, 20), date(6, 30), 0),
                       accountant
                     )
                     .flip
        june <- accountingServices.cash.startReconciliation(
                  CreateReconciliationRequest(bank.id, date(6, 1), date(6, 30), 41_000),
                  accountant
                )
        finished <- accountingServices.cash.setCleared(
                      june.reconciliation.id,
                      List(juneIncome.header.id -> 1),
                      cleared = true
                    )
      } yield assertTrue(
        may.lines.map(_.amountMinor) == List(50_000L, -12_000L), // e3 is after the period
        stillOpen == LedgerError.InvalidDraft(
          "finish the open reconciliation on this account first"
        ),
        (partReconciliationView.clearedMinor, partReconciliationView.differenceMinor) == (
          50_000L,
          -12_000L
        ),
        unbal == LedgerError.ReconciliationUnbalanced(-12_000L),
        notOn == LedgerError.LineNotOnAccount(juneIncome.header.id, 1),
        finishedReconciliationView.reconciliation.status == ReconciliationStatus.Closed,
        closed == LedgerError.ReconciliationClosed,
        overlap == LedgerError.InvalidPeriod(date(5, 20), date(6, 30)),
        june.reconciliation.openingMinor == 38_000L,
        june.lines.map(_.entryId) == List(juneIncome.header.id), // last period's lines are settled
        finished.differenceMinor == 0L
      )
    },
    test("refused: a transfer between one account and itself, and money in to a non-money account") {
      for {
        accountingServices     <- books
        sameAccountLedgerError <- accountingServices.cash
                                    .transfer(
                                      CreateTransferRequest(
                                        SystemAccounts.Cash.id,
                                        SystemAccounts.Cash.id,
                                        PriceMinor(100L),
                                        date(7, 1),
                                        None,
                                        None,
                                        None
                                      ),
                                      accountant
                                    )
                                    .flip
        notMoney <- accountingServices.cash
                      .moneyIn(
                        CreateMovementRequest(
                          SystemAccounts.Sales.id,
                          SystemAccounts.OwnersEquity.id,
                          PriceMinor(100L),
                          date(7, 1),
                          None,
                          None,
                          None,
                          None,
                          None
                        ),
                        accountant
                      )
                      .flip
      } yield assertTrue(
        sameAccountLedgerError == LedgerError.InvalidDraft(
          "a transfer needs two different accounts"
        ),
        notMoney match {
          case LedgerError.WrongAccountType(_, expected) => expected == "cash, bank or credit card"
          case _                                         => false
        }
      )
    }
  ).provideLayer(TestServices.accounting) @@ TestAspect.timeout(3.minutes)

}
