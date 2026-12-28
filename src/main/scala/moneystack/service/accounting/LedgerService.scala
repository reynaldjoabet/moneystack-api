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

  def accounts: UIO[List[Account]] = database.connect(LedgerAccountRepository.list)

  def createAccount(newAccount: NewAccount): IO[LedgerError, Account] =
    Clock.instant.flatMap { now =>
      database.transactOrRollback {
        val existingAccounts = LedgerAccountRepository.list
        for {
          _ <- check(
                 !existingAccounts.exists(_.code == newAccount.code),
                 LedgerError.DuplicateAccountCode(newAccount.code)
               )
          parent <- newAccount.parentId match {
                      case None      => Right(None)
                      case Some(pid) =>
                        existingAccounts
                          .find(_.id == pid)
                          .toRight(LedgerError.UnknownParent(pid))
                          .map(Some(_))
                    }
          _ <- parent
                 .filter(_.accountType.root != newAccount.accountType.root)
                 .map(pa =>
                   LedgerError.ParentTypeMismatch(pa.accountType.root, newAccount.accountType.root)
                 )
                 .toLeft(())
          createdAccount <- LedgerAccountRepository
                              .create(
                                Account(
                                  AccountId.assume(UUID.randomUUID()),
                                  newAccount.code,
                                  newAccount.name,
                                  newAccount.accountType,
                                  newAccount.currency.getOrElse(base),
                                  newAccount.parentId,
                                  active = true,
                                  now
                                )
                              )
                              .toRight(LedgerError.DuplicateAccountCode(newAccount.code)) // created at the same moment by another request
        } yield createdAccount
      }
    }

  def setActive(accountId: AccountId, active: Boolean): UIO[Option[Account]] =
    database.connect(LedgerAccountRepository.setActive(accountId, active))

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

  def setLock(lock: LedgerLock): UIO[Unit] =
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
      accountId: Option[AccountId]
  ): IO[LedgerError, FinancialReports.GeneralLedger] =
    ZIO.fromEither(checkPeriod(from, to)) *>
      database.transact {
        val accounts = LedgerAccountRepository.list
        val scoped   = accountId.fold(accounts)(accountId => accounts.filter(_.id == accountId))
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
