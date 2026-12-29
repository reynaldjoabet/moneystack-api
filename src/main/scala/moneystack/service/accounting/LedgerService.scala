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
        database.transact {
          SystemAccounts.all.foreach(s =>
            LedgerAccountRepository.ensure(
              LedgerAccount(s.id, s.code, s.name, s.accountType, base, None, active = true, now)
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

  def accounts: UIO[List[LedgerAccount]] = database.connect(LedgerAccountRepository.list)

  def createLedgerAccount(newLedgerAccount: NewLedgerAccount): IO[LedgerError, LedgerAccount] =
    Clock.instant.flatMap { now =>
      database.transactOrRollback {
        val existingLedgerAccounts = LedgerAccountRepository.list
        for {
          _ <- check(
                 !existingLedgerAccounts.exists(_.code == newLedgerAccount.code),
                 LedgerError.DuplicateAccountCode(newLedgerAccount.code)
               )
          parent <- newLedgerAccount.parentId match {
                      case None      => Right(None)
                      case Some(pid) =>
                        existingLedgerAccounts
                          .find(_.id == pid)
                          .toRight(LedgerError.UnknownParent(pid))
                          .map(Some(_))
                    }
          _ <- parent
                 .filter(_.accountType.root != newLedgerAccount.accountType.root)
                 .map(pa =>
                   LedgerError
                     .ParentTypeMismatch(pa.accountType.root, newLedgerAccount.accountType.root)
                 )
                 .toLeft(())
          createdLedgerAccount <- LedgerAccountRepository
                                    .create(
                                      LedgerAccount(
                                        LedgerAccountId.assume(UUID.randomUUID()),
                                        newLedgerAccount.code,
                                        newLedgerAccount.name,
                                        newLedgerAccount.accountType,
                                        newLedgerAccount.currency.getOrElse(base),
                                        newLedgerAccount.parentId,
                                        active = true,
                                        now
                                      )
                                    )
                                    .toRight(
                                      LedgerError.DuplicateAccountCode(newLedgerAccount.code)
                                    ) // created at the same moment by another request
        } yield createdLedgerAccount
      }
    }

  def setActive(ledgerAccountId: LedgerAccountId, active: Boolean): UIO[Option[LedgerAccount]] =
    database.connect(LedgerAccountRepository.setActive(ledgerAccountId, active))

  def post(newJournalEntry: LedgerApi.NewJournalEntry, by: Subject): IO[LedgerError, JournalEntry] =
    Clock.instant.flatMap { now =>
      database.transactOrRollback {
        posting
          .rate(newJournalEntry.currency, newJournalEntry.exchangeRate, newJournalEntry.date)
          .flatMap { exchangeRate =>
            val header = posting.header(
              newJournalEntry.date,
              newJournalEntry.reference,
              newJournalEntry.memo,
              newJournalEntry.currency,
              exchangeRate,
              JournalSource.Manual,
              None,
              Some(by),
              now
            )
            posting.post(header, newJournalEntry.lines, posting.chart)
          }
      }
    }

  def reverse(
      journalEntryId: JournalEntryId,
      date: LocalDate,
      by: Subject
  ): IO[LedgerError, JournalEntry] =
    Clock.instant.flatMap(now =>
      database.transactOrRollback(
        posting.reverse(journalEntryId, date, Some(by), posting.chart, now)
      )
    )

  def entry(journalEntryId: JournalEntryId): UIO[Option[JournalEntry]] =
    database.connect(JournalRepository.find(journalEntryId))

  def entries(from: LocalDate, to: LocalDate, limit: Int): UIO[List[JournalEntry]] =
    database.connect(JournalRepository.list(from, to, limit))

  def setRate(fxRate: FxRate): UIO[Unit] =
    database.connect(ExchangeRateRepository.upsert(fxRate))

  def rates(currency: CurrencyCode): UIO[List[FxRate]] =
    database.connect(ExchangeRateRepository.history(currency, 90))

  def lock: UIO[Option[LedgerLock]] = database.connect(JournalRepository.lock)

  def setLock(lock: LedgerLock): UIO[LedgerLock] =
    database.transact(JournalRepository.setLock(lock))

  def clearLock: UIO[Unit] = database.transact(JournalRepository.clearLock)

  def trialBalance(asOf: LocalDate): UIO[FinancialReports.TrialBalance] =
    database.transact(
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
    ZIO.fromEither(checkPeriod(from, to)) *>
      database.transact(
        FinancialReports.profitAndLoss(
          from,
          to,
          base,
          LedgerAccountRepository.list,
          JournalRepository.totalsBetween(from, to)
        )
      )

  def balanceSheet(asOf: LocalDate): UIO[FinancialReports.BalanceSheet] =
    database.transact(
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
      ledgerAccountId: Option[LedgerAccountId]
  ): IO[LedgerError, FinancialReports.GeneralLedger] =
    ZIO.fromEither(checkPeriod(from, to)) *>
      database.transact {
        val ledgerAccounts = LedgerAccountRepository.list
        val scoped         = ledgerAccountId.fold(ledgerAccounts)(ledgerAccountId =>
          ledgerAccounts.filter(_.id == ledgerAccountId)
        )
        FinancialReports.generalLedger(
          from,
          to,
          base,
          scoped,
          JournalRepository.totalsThrough(from.minusDays(1)),
          JournalRepository.postings(from, to)
        )
      }

}

object LedgerService {

  export LedgerApi.*
}
