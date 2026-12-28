package moneystack.service.accounting

import java.time.LocalDate
import java.util.UUID

import zio.*
import zio.test.*

import moneystack.model.accounting.*
import moneystack.model.money.{CurrencyCode, PriceMinor, Quantity}
import moneystack.model.text.{FreeText, Title}
import moneystack.service.accounting.{CashService, CatalogService, LedgerService, WorkflowService}
import moneystack.service.accounting.LedgerService.SystemAccounts
import moneystack.service.accounting.TradeService.{NewDocument, NewLine}
import moneystack.testkit.TestServices
import resourceserver.model.jose.Subject

/**
  * Drafts, recurring documents, cash movements and reconciliation over Postgres.
  */
object WorkflowIntegrationSpec extends ZIOSpecDefault {

  given CanEqual[LocalDate, LocalDate] = CanEqual.derived

  private def date(month: Int, day: Int) = LocalDate.of(2026, month, day)
  private val accountant                 = Subject.assume(UUID.randomUUID().toString)

  private val books = ZIO.service[TestServices.Accounting]

  private def customer(name: Title) =
    books.flatMap(
      _.catalog.createContact(
        CatalogService.NewContact(ContactKind.Customer, name, None, Some(CurrencyCode.USD))
      )
    )

  private def consulting(
      contact: Contact,
      date: LocalDate,
      due: Option[LocalDate] = None,
      amount: Long = 50_000
  ) =
    NewDocument(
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

  private def events(id: DocumentId) = books.flatMap(_.workflow.history(id)).map(_.map(_.kind))

  private def retainer(contact: Contact) =
    WorkflowService.NewRecurring(
      Every.Month,
      None,
      None,
      Some(4),
      consulting(contact, date(1, 31), Some(date(2, 14)), 20_000)
    )

  def spec = suite("accounting workflow, over Postgres")(
    test("drafts post nothing until issued; issuing numbers the document and starts its history") {
      for {
        services <- books
        acme     <- customer(Title("Acme Drafts"))
        vendor   <- services.catalog.createContact(
                    CatalogService.NewContact(ContactKind.Vendor, Title("Wrong side"), None, None)
                  )
        before <- services.ledger.trialBalance(date(12, 31))
        draft  <-
          services.workflow
            .saveDraft(DocumentKind.Invoice, None, consulting(acme, date(1, 5)), accountant)
        edited <- services.workflow.saveDraft(
                    DocumentKind.Invoice,
                    Some(draft.draft.id),
                    consulting(acme, date(1, 6), amount = 70_000),
                    accountant
                  )
        wrong <-
          services.workflow
            .saveDraft(DocumentKind.Invoice, None, consulting(vendor, date(1, 6)), accountant)
            .flip
        list   <- services.workflow.drafts(DocumentKind.Invoice)
        after  <- services.ledger.trialBalance(date(12, 31))
        issued <- services.workflow.issueDraft(draft.draft.id, accountant)
        again  <- services.workflow.issueDraft(draft.draft.id, accountant).flip
        _      <-
          services.workflow
            .markSent(issued.document.id, Some(FreeText("emailed to ap@acme")), accountant)
        hist <- events(issued.document.id)
        left <- services.workflow.drafts(DocumentKind.Invoice)
      } yield assertTrue(
        edited.draft.id == draft.draft.id,
        wrong == LedgerError.ContactKindMismatch(vendor.id, "customer"),
        list.map(_.document.lines.head.unitPriceMinor.map(p => p.value: Long)) == List(
          Some(70_000L)
        ),
        after.totalDebitMinor == before.totalDebitMinor, // a draft posts nothing
        (issued.document.totalMinor.value: Long) == 70_000L,
        issued.document.number.startsWith("INV-"),
        again == LedgerError.DraftNotFound(draft.draft.id),
        hist == List(DocumentEventKind.Issued, DocumentEventKind.Sent),
        left.isEmpty
      )
    },
    test("recurring invoices issue each due occurrence once, keeping payment terms") {
      for {
        services  <- books
        club      <- customer(Title("Monthly Retainer Ltd"))
        recurring <-
          services.workflow.createRecurring(DocumentKind.Invoice, retainer(club), accountant)
        first <- services.workflow.runRecurring(date(3, 31), accountant)
        again <- services.workflow.runRecurring(date(3, 31), accountant)
        later <- services.workflow.runRecurring(date(12, 31), accountant)
        docs  <-
          ZIO.foreach(first.issued)(id =>
            services.trade.document(id).someOrFailException.map(_.document)
          )
        view  <- services.workflow.recurring.map(_.find(_.recurring.id == recurring.recurring.id))
        _     <- services.trade.voidDocument(first.issued(1), date(3, 1), accountant)
        voidH <- events(first.issued(1))
      } yield assertTrue(
        docs.map(x => (x.date, x.dueDate)) == List(
          date(1, 31) -> date(2, 14),
          date(2, 28) -> date(3, 14),
          date(3, 31) -> date(4, 14)
        ),
        again.issued.isEmpty,
        later.issued.size == 1, // at most four occurrences
        view.exists(_.nextDue.isEmpty),
        voidH == List(DocumentEventKind.Issued, DocumentEventKind.Voided)
      )
    },
    test("refused: runs of the same template at once issue each occurrence once") {
      for {
        services <- books
        club     <- customer(Title("Raced Retainer"))
        _        <- services.workflow.createRecurring(DocumentKind.Invoice, retainer(club), accountant)
        reports  <-
          ZIO.foreachPar(1 to 6)(_ => services.workflow.runRecurring(date(3, 31), accountant))
        listed <- services.trade.documents(
                    DocumentKind.Invoice,
                    date(1, 1),
                    date(12, 31),
                    Some(club.id),
                    100
                  )
      } yield assertTrue(
        reports.flatMap(_.issued).size == 3,
        reports.forall(_.failed.isEmpty),
        listed.size == 3,
        listed.map(_.document.number).sorted == List("INV-000001", "INV-000002", "INV-000003")
      )
    },
    test("reconciliation ticks lines off against the statement, then carries the balance forward") {
      for {
        services <- books
        bank     <-
          services.ledger.createAccount(
            LedgerService.NewAccount(
              AccountCode("1050"),
              Title("Reconciled bank"),
              AccountType.Bank,
              None,
              None
            )
          )
        move = (amount: Long, date: LocalDate, inbound: Boolean) => {
                 val body = CashService.NewMovement(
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
                 if (inbound) services.cash.moneyIn(body, accountant)
                 else services.cash.moneyOut(body, accountant)
               }
        mayIncome  <- move(50_000, date(5, 5), true)
        mayExpense <- move(12_000, date(5, 10), false)
        juneIncome <- move(3_000, date(6, 2), true)
        may        <- services.cash.startReconciliation(
                 CashService.NewReconciliation(bank.id, date(5, 1), date(5, 31), 38_000),
                 accountant
               )
        stillOpen <- services.cash
                       .startReconciliation(
                         CashService.NewReconciliation(bank.id, date(6, 1), date(6, 30), 0),
                         accountant
                       )
                       .flip
        part <- services.cash.setCleared(
                  may.reconciliation.id,
                  List(mayIncome.header.id -> 1),
                  cleared = true
                )
        unbal <- services.cash.closeReconciliation(may.reconciliation.id).flip
        notOn <-
          services.cash
            .setCleared(may.reconciliation.id, List(juneIncome.header.id -> 1), cleared = true)
            .flip
        _ <- services.cash.setCleared(
               may.reconciliation.id,
               List(mayExpense.header.id -> 2),
               cleared = true
             )
        done   <- services.cash.closeReconciliation(may.reconciliation.id)
        closed <-
          services.cash
            .setCleared(may.reconciliation.id, List(mayExpense.header.id -> 2), cleared = false)
            .flip
        overlap <- services.cash
                     .startReconciliation(
                       CashService.NewReconciliation(bank.id, date(5, 20), date(6, 30), 0),
                       accountant
                     )
                     .flip
        june <- services.cash.startReconciliation(
                  CashService.NewReconciliation(bank.id, date(6, 1), date(6, 30), 41_000),
                  accountant
                )
        finished <- services.cash.setCleared(
                      june.reconciliation.id,
                      List(juneIncome.header.id -> 1),
                      cleared = true
                    )
      } yield assertTrue(
        may.lines.map(_.amountMinor) == List(50_000L, -12_000L), // e3 is after the period
        stillOpen == LedgerError.InvalidDraft(
          "finish the open reconciliation on this account first"
        ),
        (part.clearedMinor, part.differenceMinor) == (50_000L, -12_000L),
        unbal == LedgerError.ReconciliationUnbalanced(-12_000L),
        notOn == LedgerError.LineNotOnAccount(juneIncome.header.id, 1),
        done.reconciliation.status == ReconciliationStatus.Closed,
        closed == LedgerError.ReconciliationClosed,
        overlap == LedgerError.InvalidPeriod(date(5, 20), date(6, 30)),
        june.reconciliation.openingMinor == 38_000L,
        june.lines.map(_.entryId) == List(juneIncome.header.id), // last period's lines are settled
        finished.differenceMinor == 0L
      )
    },
    test("refused: a transfer between one account and itself, and money in to a non-money account") {
      for {
        services <- books
        same     <- services.cash
                  .transfer(
                    CashService.NewTransfer(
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
        notMoney <- services.cash
                      .moneyIn(
                        CashService.NewMovement(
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
        same == LedgerError.InvalidDraft("a transfer needs two different accounts"),
        notMoney match {
          case LedgerError.WrongAccountType(_, expected) => expected == "cash, bank or credit card"
          case _                                         => false
        }
      )
    }
  ).provideLayer(TestServices.accounting) @@ TestAspect.timeout(3.minutes)

}
