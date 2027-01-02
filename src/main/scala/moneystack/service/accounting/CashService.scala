package moneystack.service.accounting

import java.util.UUID

import zio.*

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
      newCashMovement: NewCashMovement,
      by: Subject,
      inbound: Boolean
  ): IO[LedgerError, JournalEntry] =
    Clock.instant.flatMap { now =>
      database.transactOrRollbackWithoutUser {
        val chart = posting.chart
        for {
          cashAccount <- moneyAccount(chart, newCashMovement.accountId)
          counter     <- ledgerAccount(chart, newCashMovement.counterAccountId)
          _           <- check(
                 !counter.accountType.isMoney,
                 LedgerError.WrongAccountType(
                   counter.code,
                   "a non-money account (use a transfer between money accounts)"
                 )
               )
          _ <- newCashMovement.contactId.traverse_(c =>
                 ContactRepository.find(c).toRight(LedgerError.UnknownContact(c))
               )
          ccy           = newCashMovement.currency.getOrElse(cashAccount.currency)
          exchangeRate <-
            posting.rate(ccy, newCashMovement.exchangeRate, newCashMovement.date)
          header = posting.header(
                     newCashMovement.date,
                     newCashMovement.reference,
                     newCashMovement.memo,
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
                JournalLine(cashAccount.id, Side.Debit, newCashMovement.amountMinor, None),
                JournalLine(
                  counter.id,
                  Side.Credit,
                  newCashMovement.amountMinor,
                  newCashMovement.contactId
                )
              )
            else
              List(
                JournalLine(
                  counter.id,
                  Side.Debit,
                  newCashMovement.amountMinor,
                  newCashMovement.contactId
                ),
                JournalLine(cashAccount.id, Side.Credit, newCashMovement.amountMinor, None)
              )
          journalEntry <- posting.post(header, journalLines, chart)
        } yield journalEntry
      }
    }

  def moneyIn(
      newCashMovement: NewCashMovement,
      by: Subject
  ): IO[LedgerError, JournalEntry] =
    movement(newCashMovement, by, inbound = true)

  def moneyOut(
      newCashMovement: NewCashMovement,
      by: Subject
  ): IO[LedgerError, JournalEntry] =
    movement(newCashMovement, by, inbound = false)

  def transfer(
      newCashTransfer: NewCashTransfer,
      by: Subject
  ): IO[LedgerError, JournalEntry] =
    Clock.instant.flatMap { now =>
      database.transactOrRollbackWithoutUser {
        val chart = posting.chart
        for {
          fromAccount <- moneyAccount(chart, newCashTransfer.fromAccountId)
          toAccount   <- moneyAccount(chart, newCashTransfer.toAccountId)
          _           <- check(
                 fromAccount.id != toAccount.id,
                 LedgerError.InvalidDraft("a transfer needs two different accounts")
               )
          exchangeRate <-
            posting.rate(
              fromAccount.currency,
              newCashTransfer.exchangeRate,
              newCashTransfer.date
            )
          header = posting.header(
                     newCashTransfer.date,
                     newCashTransfer.reference,
                     newCashTransfer.memo,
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
                                newCashTransfer.amountMinor,
                                None
                              ),
                              JournalLine(
                                fromAccount.id,
                                Side.Credit,
                                newCashTransfer.amountMinor,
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
      newReconciliation: NewReconciliation,
      by: Subject
  ): IO[LedgerError, ReconciliationView] =
    Clock.instant.flatMap { now =>
      database.transactOrRollbackWithoutUser {
        val stillOpen =
          LedgerError.InvalidDraft("finish the open reconciliation on this account first")
        for {
          _ <- moneyAccount(posting.chart, newReconciliation.accountId)
          _ <- check(
                 !newReconciliation.periodEnd.isBefore(
                   newReconciliation.periodStart
                 ),
                 LedgerError.InvalidPeriod(
                   newReconciliation.periodStart,
                   newReconciliation.periodEnd
                 )
               )
          _ <- check(
                 !WorkflowRepository
                   .reconciliations(newReconciliation.accountId)
                   .exists(_.status == ReconciliationStatus.Open),
                 stillOpen
               )
          lastReconciliation = WorkflowRepository.lastClosed(newReconciliation.accountId)
          _                 <- check(
                 lastReconciliation.forall(
                   _.periodEnd.isBefore(newReconciliation.periodStart)
                 ),
                 LedgerError.InvalidPeriod(
                   newReconciliation.periodStart,
                   newReconciliation.periodEnd
                 )
               )
          reconciliation <-
            WorkflowRepository
              .createReconciliation(
                Reconciliation(
                  ReconciliationId.assume(UUID.randomUUID()),
                  newReconciliation.accountId,
                  newReconciliation.periodStart,
                  newReconciliation.periodEnd,
                  lastReconciliation.fold(0L)(_.closingMinor),
                  newReconciliation.closingMinor,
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
