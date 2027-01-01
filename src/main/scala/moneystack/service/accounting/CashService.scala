package moneystack.service.accounting

import java.util.UUID

import zio.*

import moneystack.http.request.accounting.{
  CreateMovementRequest,
  CreateReconciliationRequest,
  CreateTransferRequest
}
import moneystack.model.accounting.*
import moneystack.model.error.LedgerError
import moneystack.repository.accounting.{ContactRepository, WorkflowRepository}
import moneystack.repository.UserDatabase
import resourceserver.model.jose.Subject
import cats.syntax.all.*
import com.augustnagro.magnum.{DbCon, DbTx}
import AccountingChecks.*

/**
  * Money in, money out and transfers between money accounts, and bank reconciliations.
  */
final class CashService(database: UserDatabase, posting: PostingService) {

  private def ledgerAccount(
      chart: Map[LedgerAccountId, LedgerAccount],
      ledgerAccountId: LedgerAccountId
  ): LedgerResult[LedgerAccount] =
    chart.get(ledgerAccountId).toRight(LedgerError.UnknownAccount(ledgerAccountId))

  private def moneyAccount(
      chart: Map[LedgerAccountId, LedgerAccount],
      ledgerAccountId: LedgerAccountId
  ): LedgerResult[LedgerAccount] =
    ledgerAccount(chart, ledgerAccountId).flatMap(a =>
      check(
        a.accountType.isMoney,
        LedgerError.WrongAccountType(a.code, "cash, bank or credit card")
      ).as(a)
    )

  private def movement(
      createMovementRequest: CreateMovementRequest,
      by: Subject,
      inbound: Boolean
  ): IO[LedgerError, JournalEntry] =
    Clock.instant.flatMap { now =>
      database.transactOrRollbackWithoutUser {
        val chart = posting.chart
        for {
          cashAccount <- moneyAccount(chart, createMovementRequest.accountId)
          counter     <- ledgerAccount(chart, createMovementRequest.counterAccountId)
          _           <- check(
                 !counter.accountType.isMoney,
                 LedgerError.WrongAccountType(
                   counter.code,
                   "a non-money account (use a transfer between money accounts)"
                 )
               )
          _ <- createMovementRequest.contactId.traverse_(c =>
                 ContactRepository.find(c).toRight(LedgerError.UnknownContact(c))
               )
          ccy           = createMovementRequest.currency.getOrElse(cashAccount.currency)
          exchangeRate <-
            posting.rate(ccy, createMovementRequest.exchangeRate, createMovementRequest.date)
          header = posting.header(
                     createMovementRequest.date,
                     createMovementRequest.reference,
                     createMovementRequest.memo,
                     ccy,
                     exchangeRate,
                     if (inbound) JournalSource.MoneyIn else JournalSource.MoneyOut,
                     None,
                     Some(by),
                     now
                   )
          journalLines =
            if (inbound)
              List(
                JournalLine(cashAccount.id, Side.Debit, createMovementRequest.amountMinor, None),
                JournalLine(
                  counter.id,
                  Side.Credit,
                  createMovementRequest.amountMinor,
                  createMovementRequest.contactId
                )
              )
            else
              List(
                JournalLine(
                  counter.id,
                  Side.Debit,
                  createMovementRequest.amountMinor,
                  createMovementRequest.contactId
                ),
                JournalLine(cashAccount.id, Side.Credit, createMovementRequest.amountMinor, None)
              )
          journalEntry <- posting.post(header, journalLines, chart)
        } yield journalEntry
      }
    }

  def moneyIn(
      createMovementRequest: CreateMovementRequest,
      by: Subject
  ): IO[LedgerError, JournalEntry] =
    movement(createMovementRequest, by, inbound = true)

  def moneyOut(
      createMovementRequest: CreateMovementRequest,
      by: Subject
  ): IO[LedgerError, JournalEntry] =
    movement(createMovementRequest, by, inbound = false)

  def transfer(
      createTransferRequest: CreateTransferRequest,
      by: Subject
  ): IO[LedgerError, JournalEntry] =
    Clock.instant.flatMap { now =>
      database.transactOrRollbackWithoutUser {
        val chart = posting.chart
        for {
          fromAccount <- moneyAccount(chart, createTransferRequest.fromAccountId)
          toAccount   <- moneyAccount(chart, createTransferRequest.toAccountId)
          _           <- check(
                 fromAccount.id != toAccount.id,
                 LedgerError.InvalidDraft("a transfer needs two different accounts")
               )
          exchangeRate <-
            posting.rate(
              fromAccount.currency,
              createTransferRequest.exchangeRate,
              createTransferRequest.date
            )
          header = posting.header(
                     createTransferRequest.date,
                     createTransferRequest.reference,
                     createTransferRequest.memo,
                     fromAccount.currency,
                     exchangeRate,
                     JournalSource.Transfer,
                     None,
                     Some(by),
                     now
                   )
          journalEntry <- posting.post(
                            header,
                            List(
                              JournalLine(
                                toAccount.id,
                                Side.Debit,
                                createTransferRequest.amountMinor,
                                None
                              ),
                              JournalLine(
                                fromAccount.id,
                                Side.Credit,
                                createTransferRequest.amountMinor,
                                None
                              )
                            ),
                            chart
                          )
        } yield journalEntry
      }
    }

  // ---- reconciliation ----

  /**
    * Lines in the account's own currency, signed so the usual balance is positive.
    */
  private def view(reconciliation: Reconciliation)(using DbCon): LedgerResult[ReconciliationView] =
    posting.chart
      .get(reconciliation.accountId)
      .toRight(LedgerError.UnknownAccount(reconciliation.accountId))
      .map { ledgerAccount =>
        val reconciliationLines = WorkflowRepository.accountLines(reconciliation).map { l =>
          val amount =
            if (ledgerAccount.currency == posting.baseCurrency) l.baseAmountMinor else l.amountMinor
          val signed =
            if (l.side == Side.Debit) Ledger.balance(ledgerAccount.accountType, amount, 0)
            else Ledger.balance(ledgerAccount.accountType, 0, amount)
          ReconciliationLine(l.entryId, l.lineNo, l.date, l.reference, l.memo, signed, l.cleared)
        }
        val (cleared, diff) = Reconcile.difference(reconciliation, reconciliationLines)
        ReconciliationView(reconciliation, reconciliationLines, cleared, diff)
      }

  def startReconciliation(
      createReconciliationRequest: CreateReconciliationRequest,
      by: Subject
  ): IO[LedgerError, ReconciliationView] =
    Clock.instant.flatMap { now =>
      database.transactOrRollbackWithoutUser {
        val stillOpen =
          LedgerError.InvalidDraft("finish the open reconciliation on this account first")
        for {
          _ <- moneyAccount(posting.chart, createReconciliationRequest.accountId)
          _ <- check(
                 !createReconciliationRequest.periodEnd.isBefore(
                   createReconciliationRequest.periodStart
                 ),
                 LedgerError.InvalidPeriod(
                   createReconciliationRequest.periodStart,
                   createReconciliationRequest.periodEnd
                 )
               )
          _ <- check(
                 !WorkflowRepository
                   .reconciliations(createReconciliationRequest.accountId)
                   .exists(_.status == ReconciliationStatus.Open),
                 stillOpen
               )
          lastReconciliation = WorkflowRepository.lastClosed(createReconciliationRequest.accountId)
          _                 <- check(
                 lastReconciliation.forall(
                   _.periodEnd.isBefore(createReconciliationRequest.periodStart)
                 ),
                 LedgerError.InvalidPeriod(
                   createReconciliationRequest.periodStart,
                   createReconciliationRequest.periodEnd
                 )
               )
          reconciliation <-
            WorkflowRepository
              .createReconciliation(
                Reconciliation(
                  ReconciliationId.assume(UUID.randomUUID()),
                  createReconciliationRequest.accountId,
                  createReconciliationRequest.periodStart,
                  createReconciliationRequest.periodEnd,
                  lastReconciliation.fold(0L)(_.closingMinor),
                  createReconciliationRequest.closingMinor,
                  ReconciliationStatus.Open,
                  by,
                  now,
                  None
                )
              )
              .toRight(stillOpen) // started at the same moment by another request
          shown <- view(reconciliation)
        } yield shown
      }
    }

  private def find(reconciliationId: ReconciliationId)(using DbCon): LedgerResult[Reconciliation] =
    WorkflowRepository
      .reconciliation(reconciliationId)
      .toRight(LedgerError.ReconciliationNotFound(reconciliationId))

  def reconciliation(reconciliationId: ReconciliationId): IO[LedgerError, ReconciliationView] =
    database.transactOrRollbackWithoutUser(find(reconciliationId).flatMap(view))

  def reconciliations(ledgerAccountId: LedgerAccountId): UIO[List[Reconciliation]] =
    database.connectWithoutUser(WorkflowRepository.reconciliations(ledgerAccountId))

  def setCleared(
      reconciliationId: ReconciliationId,
      lines: List[(JournalEntryId, Int)],
      cleared: Boolean
  ): IO[LedgerError, ReconciliationView] =
    database.transactOrRollbackWithoutUser {
      for {
        reconciliation            <- openReconciliation(reconciliationId)
        currentReconciliationView <- view(reconciliation)
        _                         <-
          lines.traverse_((e, n) =>
            check(
              currentReconciliationView.lines.exists(l => l.entryId == e && l.lineNo == n),
              LedgerError.LineNotOnAccount(e, n)
            )
          )
        _      = WorkflowRepository.setCleared(reconciliationId, lines, cleared)
        shown <- view(reconciliation)
      } yield shown
    }

  def closeReconciliation(reconciliationId: ReconciliationId): IO[LedgerError, ReconciliationView] =
    Clock.instant.flatMap { now =>
      database.transactOrRollbackWithoutUser {
        for {
          foundReconciliation <- openReconciliation(reconciliationId)
          shown               <- view(foundReconciliation)
          _                   <-
            check(
              shown.differenceMinor == 0L,
              LedgerError.ReconciliationUnbalanced(shown.differenceMinor)
            )
          closedReconciliation <-
            WorkflowRepository
              .close(reconciliationId, now)
              .toRight(LedgerError.ReconciliationClosed) // closed at the same moment by another request
        } yield shown.copy(reconciliation = closedReconciliation)
      }
    }

  private def openReconciliation(
      reconciliationId: ReconciliationId
  )(using DbTx): LedgerResult[Reconciliation] =
    WorkflowRepository
      .reconciliationForUpdate(reconciliationId)
      .toRight(LedgerError.ReconciliationNotFound(reconciliationId))
      .flatMap(r =>
        check(r.status == ReconciliationStatus.Open, LedgerError.ReconciliationClosed).as(r)
      )

}
