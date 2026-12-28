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
import Steps.*

/**
  * Money in, money out and transfers between money accounts, and bank reconciliations.
  */
final class CashService(database: CommonDatabase, posting: Posting) {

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
      b: NewMovement,
      by: Subject,
      inbound: Boolean
  ): IO[LedgerError, JournalEntry] =
    Clock.instant.flatMap { now =>
      database.runOrRollback {
        val chart = posting.chart
        for {
          cash    <- money(chart, b.accountId)
          counter <- account(chart, b.counterAccountId)
          _       <- check(
                 !counter.accountType.isMoney,
                 LedgerError.WrongAccountType(
                   counter.code,
                   "a non-money account (use a transfer between money accounts)"
                 )
               )
          _ <- b.contactId.traverse_(c =>
                 ContactRepository.find(c).toRight(LedgerError.UnknownContact(c))
               )
          ccy    = b.currency.getOrElse(cash.currency)
          rate  <- posting.rate(ccy, b.exchangeRate, b.date)
          header = posting.header(
                     b.date,
                     b.reference,
                     b.memo,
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
                JournalLine(cash.id, Side.Debit, b.amountMinor, None),
                JournalLine(counter.id, Side.Credit, b.amountMinor, b.contactId)
              )
            else
              List(
                JournalLine(counter.id, Side.Debit, b.amountMinor, b.contactId),
                JournalLine(cash.id, Side.Credit, b.amountMinor, None)
              )
          entry <- posting.post(header, lines, chart)
        } yield entry
      }
    }

  def moneyIn(b: NewMovement, by: Subject): IO[LedgerError, JournalEntry] =
    movement(b, by, inbound = true)

  def moneyOut(b: NewMovement, by: Subject): IO[LedgerError, JournalEntry] =
    movement(b, by, inbound = false)

  def transfer(b: NewTransfer, by: Subject): IO[LedgerError, JournalEntry] =
    Clock.instant.flatMap { now =>
      database.runOrRollback {
        val chart = posting.chart
        for {
          from <- money(chart, b.fromAccountId)
          to   <- money(chart, b.toAccountId)
          _    <- check(
                 from.id != to.id,
                 LedgerError.InvalidDraft("a transfer needs two different accounts")
               )
          rate  <- posting.rate(from.currency, b.exchangeRate, b.date)
          header = posting.header(
                     b.date,
                     b.reference,
                     b.memo,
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
                       JournalLine(to.id, Side.Debit, b.amountMinor, None),
                       JournalLine(from.id, Side.Credit, b.amountMinor, None)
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
  private def view(r: Reconciliation)(using DbCon): R[ReconciliationView] =
    posting.chart.get(r.accountId).toRight(LedgerError.UnknownAccount(r.accountId)).map { acct =>
      val lines = OfficeRepository.accountLines(r).map { l =>
        val amount = if (acct.currency == posting.baseCurrency) l.baseAmountMinor else l.amountMinor
        val signed =
          if (l.side == Side.Debit) Ledger.balance(acct.accountType, amount, 0)
          else Ledger.balance(acct.accountType, 0, amount)
        ReconLine(l.entryId, l.lineNo, l.date, l.reference, l.memo, signed, l.cleared)
      }
      val (cleared, diff) = Reconcile.difference(r, lines)
      ReconciliationView(r, lines, cleared, diff)
    }

  def startReconciliation(b: NewReconciliation, by: Subject): IO[LedgerError, ReconciliationView] =
    Clock.instant.flatMap { now =>
      database.runOrRollback {
        val stillOpen =
          LedgerError.InvalidDraft("finish the open reconciliation on this account first")
        for {
          _ <- money(posting.chart, b.accountId)
          _ <- check(
                 !b.periodEnd.isBefore(b.periodStart),
                 LedgerError.InvalidPeriod(b.periodStart, b.periodEnd)
               )
          _ <- check(
                 !OfficeRepository
                   .reconciliations(b.accountId)
                   .exists(_.status == ReconciliationStatus.Open),
                 stillOpen
               )
          last = OfficeRepository.lastClosed(b.accountId)
          _   <- check(
                 last.forall(_.periodEnd.isBefore(b.periodStart)),
                 LedgerError.InvalidPeriod(b.periodStart, b.periodEnd)
               )
          r <- OfficeRepository
                 .createReconciliation(
                   Reconciliation(
                     ReconciliationId.assume(UUID.randomUUID()),
                     b.accountId,
                     b.periodStart,
                     b.periodEnd,
                     last.fold(0L)(_.closingMinor),
                     b.closingMinor,
                     ReconciliationStatus.Open,
                     by,
                     now,
                     None
                   )
                 )
                 .toRight(stillOpen) // started at the same moment by another request
          v <- view(r)
        } yield v
      }
    }

  private def find(id: ReconciliationId)(using DbCon): R[Reconciliation] =
    OfficeRepository.reconciliation(id).toRight(LedgerError.ReconciliationNotFound(id))

  def reconciliation(id: ReconciliationId): IO[LedgerError, ReconciliationView] =
    database.runOrRollback(find(id).flatMap(view))

  def reconciliations(account: AccountId): UIO[List[Reconciliation]] =
    database.run(OfficeRepository.reconciliations(account))

  def setCleared(
      id: ReconciliationId,
      lines: List[(JournalEntryId, Int)],
      cleared: Boolean
  ): IO[LedgerError, ReconciliationView] =
    database.runOrRollback {
      for {
        r       <- open(id)
        current <- view(r)
        _       <-
          lines.traverse_((e, n) =>
            check(
              current.lines.exists(l => l.entryId == e && l.lineNo == n),
              LedgerError.LineNotOnAccount(e, n)
            )
          )
        _  = OfficeRepository.setCleared(id, lines, cleared)
        v <- view(r)
      } yield v
    }

  def closeReconciliation(id: ReconciliationId): IO[LedgerError, ReconciliationView] =
    Clock.instant.flatMap { now =>
      database.runOrRollback {
        for {
          r <- open(id)
          v <- view(r)
          _ <-
            check(v.differenceMinor == 0L, LedgerError.ReconciliationUnbalanced(v.differenceMinor))
          _ <- check(OfficeRepository.close(id, now), LedgerError.ReconciliationClosed) // closed at the same moment by another request
        } yield v.copy(reconciliation =
          r.copy(status = ReconciliationStatus.Closed, closedAt = Some(now))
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
