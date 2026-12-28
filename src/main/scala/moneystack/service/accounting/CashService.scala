package moneystack.service.accounting

import java.util.UUID

import zio.*

import moneystack.model.accounting.*
import moneystack.model.accounting.CashApi
import moneystack.repository.accounting.{ContactRepository, OfficeRepository}
import resourceserver.infra.CommonDatabase
import resourceserver.model.jose.Subject
import cats.syntax.all.*
import com.augustnagro.magnum.{DbCon, DbTx}
import AccountingChecks.*

/**
  * Money in, money out and transfers between money accounts, and bank reconciliations.
  */
final class CashService(database: CommonDatabase, posting: PostingService) {

  import CashService.*

  private def account(chart: Map[AccountId, Account], id: AccountId): R[Account] =
    chart.get(id).toRight(LedgerError.UnknownAccount(id))

  private def money(chart: Map[AccountId, Account], id: AccountId): R[Account] =
    account(chart, id).flatMap(a =>
      check(
        a.accountType.isMoney,
        LedgerError.WrongAccountType(a.code, "cash, bank or credit card")
      ).as(a)
    )

  private def movement(
      request: NewMovement,
      by: Subject,
      inbound: Boolean
  ): IO[LedgerError, JournalEntry] =
    Clock.instant.flatMap { now =>
      database.runOrRollback {
        val chart = posting.chart
        for {
          cash    <- money(chart, request.accountId)
          counter <- account(chart, request.counterAccountId)
          _       <- check(
                 !counter.accountType.isMoney,
                 LedgerError.WrongAccountType(
                   counter.code,
                   "a non-money account (use a transfer between money accounts)"
                 )
               )
          _ <- request.contactId.traverse_(c =>
                 ContactRepository.find(c).toRight(LedgerError.UnknownContact(c))
               )
          ccy    = request.currency.getOrElse(cash.currency)
          rate  <- posting.rate(ccy, request.exchangeRate, request.date)
          header = posting.header(
                     request.date,
                     request.reference,
                     request.memo,
                     ccy,
                     rate,
                     if (inbound) JournalSource.MoneyIn else JournalSource.MoneyOut,
                     None,
                     Some(by),
                     now
                   )
          lines =
            if (inbound)
              List(
                JournalLine(cash.id, Side.Debit, request.amountMinor, None),
                JournalLine(counter.id, Side.Credit, request.amountMinor, request.contactId)
              )
            else
              List(
                JournalLine(counter.id, Side.Debit, request.amountMinor, request.contactId),
                JournalLine(cash.id, Side.Credit, request.amountMinor, None)
              )
          entry <- posting.post(header, lines, chart)
        } yield entry
      }
    }

  def moneyIn(request: NewMovement, by: Subject): IO[LedgerError, JournalEntry] =
    movement(request, by, inbound = true)

  def moneyOut(request: NewMovement, by: Subject): IO[LedgerError, JournalEntry] =
    movement(request, by, inbound = false)

  def transfer(request: NewTransfer, by: Subject): IO[LedgerError, JournalEntry] =
    Clock.instant.flatMap { now =>
      database.runOrRollback {
        val chart = posting.chart
        for {
          from <- money(chart, request.fromAccountId)
          to   <- money(chart, request.toAccountId)
          _    <- check(
                 from.id != to.id,
                 LedgerError.InvalidDraft("a transfer needs two different accounts")
               )
          rate  <- posting.rate(from.currency, request.exchangeRate, request.date)
          header = posting.header(
                     request.date,
                     request.reference,
                     request.memo,
                     from.currency,
                     rate,
                     JournalSource.Transfer,
                     None,
                     Some(by),
                     now
                   )
          entry <- posting.post(
                     header,
                     List(
                       JournalLine(to.id, Side.Debit, request.amountMinor, None),
                       JournalLine(from.id, Side.Credit, request.amountMinor, None)
                     ),
                     chart
                   )
        } yield entry
      }
    }

  // ---- reconciliation ----

  /**
    * Lines in the account's own currency, signed so the usual balance is positive.
    */
  private def view(reconciliation: Reconciliation)(using DbCon): R[ReconciliationView] =
    posting.chart
      .get(reconciliation.accountId)
      .toRight(LedgerError.UnknownAccount(reconciliation.accountId))
      .map { account =>
        val lines = OfficeRepository.accountLines(reconciliation).map { l =>
          val amount =
            if (account.currency == posting.baseCurrency) l.baseAmountMinor else l.amountMinor
          val signed =
            if (l.side == Side.Debit) Ledger.balance(account.accountType, amount, 0)
            else Ledger.balance(account.accountType, 0, amount)
          ReconLine(l.entryId, l.lineNo, l.date, l.reference, l.memo, signed, l.cleared)
        }
        val (cleared, diff) = Reconcile.difference(reconciliation, lines)
        ReconciliationView(reconciliation, lines, cleared, diff)
      }

  def startReconciliation(
      request: NewReconciliation,
      by: Subject
  ): IO[LedgerError, ReconciliationView] =
    Clock.instant.flatMap { now =>
      database.runOrRollback {
        val stillOpen =
          LedgerError.InvalidDraft("finish the open reconciliation on this account first")
        for {
          _ <- money(posting.chart, request.accountId)
          _ <- check(
                 !request.periodEnd.isBefore(request.periodStart),
                 LedgerError.InvalidPeriod(request.periodStart, request.periodEnd)
               )
          _ <- check(
                 !OfficeRepository
                   .reconciliations(request.accountId)
                   .exists(_.status == ReconciliationStatus.Open),
                 stillOpen
               )
          last = OfficeRepository.lastClosed(request.accountId)
          _   <- check(
                 last.forall(_.periodEnd.isBefore(request.periodStart)),
                 LedgerError.InvalidPeriod(request.periodStart, request.periodEnd)
               )
          reconciliation <- OfficeRepository
                              .createReconciliation(
                                Reconciliation(
                                  ReconciliationId.assume(UUID.randomUUID()),
                                  request.accountId,
                                  request.periodStart,
                                  request.periodEnd,
                                  last.fold(0L)(_.closingMinor),
                                  request.closingMinor,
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

  private def find(id: ReconciliationId)(using DbCon): R[Reconciliation] =
    OfficeRepository.reconciliation(id).toRight(LedgerError.ReconciliationNotFound(id))

  def reconciliation(id: ReconciliationId): IO[LedgerError, ReconciliationView] =
    database.runOrRollback(find(id).flatMap(view))

  def reconciliations(accountId: AccountId): UIO[List[Reconciliation]] =
    database.run(OfficeRepository.reconciliations(accountId))

  def setCleared(
      id: ReconciliationId,
      lines: List[(JournalEntryId, Int)],
      cleared: Boolean
  ): IO[LedgerError, ReconciliationView] =
    database.runOrRollback {
      for {
        reconciliation <- open(id)
        current        <- view(reconciliation)
        _              <-
          lines.traverse_((e, n) =>
            check(
              current.lines.exists(l => l.entryId == e && l.lineNo == n),
              LedgerError.LineNotOnAccount(e, n)
            )
          )
        _      = OfficeRepository.setCleared(id, lines, cleared)
        shown <- view(reconciliation)
      } yield shown
    }

  def closeReconciliation(id: ReconciliationId): IO[LedgerError, ReconciliationView] =
    Clock.instant.flatMap { now =>
      database.runOrRollback {
        for {
          found <- open(id)
          shown <- view(found)
          _     <-
            check(
              shown.differenceMinor == 0L,
              LedgerError.ReconciliationUnbalanced(shown.differenceMinor)
            )
          _ <- check(OfficeRepository.close(id, now), LedgerError.ReconciliationClosed) // closed at the same moment by another request
        } yield shown.copy(reconciliation =
          found.copy(status = ReconciliationStatus.Closed, closedAt = Some(now))
        )
      }
    }

  private def open(id: ReconciliationId)(using DbTx): R[Reconciliation] =
    OfficeRepository
      .reconciliationForUpdate(id)
      .toRight(LedgerError.ReconciliationNotFound(id))
      .flatMap(r =>
        check(r.status == ReconciliationStatus.Open, LedgerError.ReconciliationClosed).as(r)
      )

}

object CashService {

  export CashApi.*
}
