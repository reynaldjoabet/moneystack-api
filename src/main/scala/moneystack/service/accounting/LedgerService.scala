package moneystack.service.accounting

import java.time.LocalDate
import java.util.UUID

import zio.*

import moneystack.model.accounting.*
import moneystack.model.accounting.LedgerApi
import moneystack.model.money.CurrencyCode
import moneystack.repository.accounting.{
  ExchangeRateRepository,
  JournalRepository,
  LedgerAccountRepository
}
import moneystack.service.accounting.FinancialReports
import resourceserver.infra.CommonDatabase
import resourceserver.model.jose.Subject
import AccountingChecks.*

/**
  * Double-entry general ledger: chart of accounts, balanced journal entries in any currency (valued
  * in the base currency at a recorded rate), reversals, period locking, and the core statements.
  */
final class LedgerService(database: CommonDatabase, posting: PostingService) {

  import LedgerService.*

  private val base = posting.baseCurrency

  /**
    * Creates the system accounts that automated postings rely on, unless they are there. Fails when
    * they are kept in another currency: every amount in the books would then be read in the wrong
    * one.
    */
  val bootstrap: Task[Unit] =
    Clock.instant
      .flatMap { now =>
        database.runInTransaction {
          SystemAccounts.all.foreach(s =>
            LedgerAccountRepository.ensure(
              Account(s.id, s.code, s.name, s.accountType, base, None, active = true, now)
            )
          )
          LedgerAccountRepository.list.find(_.id == SystemAccounts.all.head.id).map(_.currency)
        }
      }
      .flatMap { kept =>
        ZIO
          .fail(
            IllegalStateException(
              s"BASE_CURRENCY is $base, but the books are kept in ${kept.mkString}"
            )
          )
          .unless(kept.contains(base))
          .unit
      }

  def accounts: UIO[List[Account]] = database.run(LedgerAccountRepository.list)

  def createAccount(request: NewAccount): IO[LedgerError, Account] =
    Clock.instant.flatMap { now =>
      database.runOrRollback {
        val existing = LedgerAccountRepository.list
        for {
          _ <- check(
                 !existing.exists(_.code == request.code),
                 LedgerError.DuplicateAccountCode(request.code)
               )
          parent <- request.parentId match {
                      case None      => Right(None)
                      case Some(pid) =>
                        existing
                          .find(_.id == pid)
                          .toRight(LedgerError.UnknownParent(pid))
                          .map(Some(_))
                    }
          _ <- parent
                 .filter(_.accountType.root != request.accountType.root)
                 .map(pa =>
                   LedgerError.ParentTypeMismatch(pa.accountType.root, request.accountType.root)
                 )
                 .toLeft(())
          created <- LedgerAccountRepository
                       .create(
                         Account(
                           AccountId.assume(UUID.randomUUID()),
                           request.code,
                           request.name,
                           request.accountType,
                           request.currency.getOrElse(base),
                           request.parentId,
                           active = true,
                           now
                         )
                       )
                       .toRight(LedgerError.DuplicateAccountCode(request.code)) // created at the same moment by another request
        } yield created
      }
    }

  def setActive(id: AccountId, active: Boolean): UIO[Option[Account]] =
    database.run(LedgerAccountRepository.setActive(id, active))

  def post(draft: LedgerApi.Draft, by: Subject): IO[LedgerError, JournalEntry] =
    Clock.instant.flatMap { now =>
      database.runOrRollback {
        posting.rate(draft.currency, draft.exchangeRate, draft.date).flatMap { rate =>
          val header = posting.header(
            draft.date,
            draft.reference,
            draft.memo,
            draft.currency,
            rate,
            JournalSource.Manual,
            None,
            Some(by),
            now
          )
          posting.post(header, draft.lines, posting.chart)
        }
      }
    }

  def reverse(id: JournalEntryId, date: LocalDate, by: Subject): IO[LedgerError, JournalEntry] =
    Clock.instant.flatMap(now =>
      database.runOrRollback(posting.reverse(id, date, Some(by), posting.chart, now))
    )

  def entry(id: JournalEntryId): UIO[Option[JournalEntry]] =
    database.run(JournalRepository.find(id))

  def entries(from: LocalDate, to: LocalDate, limit: Int): UIO[List[JournalEntry]] =
    database.run(JournalRepository.list(from, to, limit))

  def setRate(rate: FxRate): UIO[Unit] = database.run(ExchangeRateRepository.upsert(rate))

  def rates(currency: CurrencyCode): UIO[List[FxRate]] =
    database.run(ExchangeRateRepository.history(currency, 90))

  def lock: UIO[Option[LedgerLock]] = database.run(JournalRepository.lock)

  def setLock(lock: LedgerLock): UIO[Unit] =
    database.runInTransaction(JournalRepository.setLock(lock))

  def clearLock: UIO[Unit] = database.runInTransaction(JournalRepository.clearLock)

  def trialBalance(asOf: LocalDate): UIO[FinancialReports.TrialBalance] =
    database.runInTransaction(
      FinancialReports.trialBalance(
        asOf,
        base,
        LedgerAccountRepository.list,
        JournalRepository.totalsThrough(asOf)
      )
    )

  def profitAndLoss(
      from: LocalDate,
      to: LocalDate
  ): IO[LedgerError, FinancialReports.ProfitAndLoss] =
    ZIO.fromEither(period(from, to)) *>
      database.runInTransaction(
        FinancialReports.profitAndLoss(
          from,
          to,
          base,
          LedgerAccountRepository.list,
          JournalRepository.totalsBetween(from, to)
        )
      )

  def balanceSheet(asOf: LocalDate): UIO[FinancialReports.BalanceSheet] =
    database.runInTransaction(
      FinancialReports.balanceSheet(
        asOf,
        base,
        LedgerAccountRepository.list,
        JournalRepository.totalsThrough(asOf)
      )
    )

  def generalLedger(
      from: LocalDate,
      to: LocalDate,
      accountId: Option[AccountId]
  ): IO[LedgerError, FinancialReports.GeneralLedger] =
    ZIO.fromEither(period(from, to)) *>
      database.runInTransaction {
        val accounts = LedgerAccountRepository.list
        val scoped   = accountId.fold(accounts)(id => accounts.filter(_.id == id))
        FinancialReports.generalLedger(
          from,
          to,
          base,
          scoped,
          JournalRepository.totalsThrough(from.minusDays(1)),
          JournalRepository.rows(from, to)
        )
      }

}

object LedgerService {

  export LedgerApi.*
}
