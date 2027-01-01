package moneystack.service.accounting

import java.time.LocalDate
import java.util.UUID

import zio.*

import moneystack.http.request.accounting.{CreateLedgerAccountRequest, PostJournalEntryRequest}
import moneystack.model.accounting.*
import moneystack.model.error.LedgerError
import moneystack.model.money.CurrencyCode
import moneystack.repository.accounting.{
  ExchangeRateRepository,
  JournalRepository,
  LedgerAccountRepository
}
import moneystack.repository.UserDatabase
import resourceserver.model.jose.Subject
import AccountingChecks.*

/**
  * Double-entry general ledger: chart of accounts, balanced journal entries in any currency (valued
  * in the base currency at a recorded rate), reversals, period locking, and the core statements.
  */
final class LedgerService(database: UserDatabase, posting: PostingService) {

  private val base = posting.baseCurrency

  /**
    * Creates the system accounts that automated postings rely on, unless they are there. Fails when
    * they are kept in another currency: every amount in the books would then be read in the wrong
    * one.
    */
  val bootstrap: Task[Unit] =
    Clock.instant
      .flatMap { now =>
        database.transactWithoutUser {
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

  def accounts: UIO[List[LedgerAccount]] = database.connectWithoutUser(LedgerAccountRepository.list)

  def createLedgerAccount(
      createLedgerAccountRequest: CreateLedgerAccountRequest
  ): IO[LedgerError, LedgerAccount] =
    Clock.instant.flatMap { now =>
      database.transactOrRollbackWithoutUser {
        val existingLedgerAccounts = LedgerAccountRepository.list
        for {
          _ <- check(
                 !existingLedgerAccounts.exists(_.code == createLedgerAccountRequest.code),
                 LedgerError.DuplicateAccountCode(createLedgerAccountRequest.code)
               )
          parent <- createLedgerAccountRequest.parentId match {
                      case None      => Right(None)
                      case Some(pid) =>
                        existingLedgerAccounts
                          .find(_.id == pid)
                          .toRight(LedgerError.UnknownParent(pid))
                          .map(Some(_))
                    }
          _ <- parent
                 .filter(_.accountType.root != createLedgerAccountRequest.accountType.root)
                 .map(pa =>
                   LedgerError
                     .ParentTypeMismatch(
                       pa.accountType.root,
                       createLedgerAccountRequest.accountType.root
                     )
                 )
                 .toLeft(())
          createdLedgerAccount <- LedgerAccountRepository
                                    .create(
                                      LedgerAccount(
                                        LedgerAccountId.assume(UUID.randomUUID()),
                                        createLedgerAccountRequest.code,
                                        createLedgerAccountRequest.name,
                                        createLedgerAccountRequest.accountType,
                                        createLedgerAccountRequest.currency.getOrElse(base),
                                        createLedgerAccountRequest.parentId,
                                        active = true,
                                        now
                                      )
                                    )
                                    .toRight(
                                      LedgerError.DuplicateAccountCode(
                                        createLedgerAccountRequest.code
                                      )
                                    ) // created at the same moment by another request
        } yield createdLedgerAccount
      }
    }

  def setActive(ledgerAccountId: LedgerAccountId, active: Boolean): UIO[Option[LedgerAccount]] =
    database.connectWithoutUser(LedgerAccountRepository.setActive(ledgerAccountId, active))

  def post(
      postJournalEntryRequest: PostJournalEntryRequest,
      by: Subject
  ): IO[LedgerError, JournalEntry] =
    Clock.instant.flatMap { now =>
      database.transactOrRollbackWithoutUser {
        posting
          .rate(
            postJournalEntryRequest.currency,
            postJournalEntryRequest.exchangeRate,
            postJournalEntryRequest.date
          )
          .flatMap { exchangeRate =>
            val header = posting.header(
              postJournalEntryRequest.date,
              postJournalEntryRequest.reference,
              postJournalEntryRequest.memo,
              postJournalEntryRequest.currency,
              exchangeRate,
              JournalSource.Manual,
              None,
              Some(by),
              now
            )
            posting.post(header, postJournalEntryRequest.lines, posting.chart)
          }
      }
    }

  def reverse(
      journalEntryId: JournalEntryId,
      date: LocalDate,
      by: Subject
  ): IO[LedgerError, JournalEntry] =
    Clock.instant.flatMap(now =>
      database.transactOrRollbackWithoutUser(
        posting.reverse(journalEntryId, date, Some(by), posting.chart, now)
      )
    )

  def entry(journalEntryId: JournalEntryId): UIO[Option[JournalEntry]] =
    database.connectWithoutUser(JournalRepository.find(journalEntryId))

  def entries(from: LocalDate, to: LocalDate, limit: Int): UIO[List[JournalEntry]] =
    database.connectWithoutUser(JournalRepository.list(from, to, limit))

  def setRate(fxRate: FxRate): UIO[Unit] =
    database.connectWithoutUser(ExchangeRateRepository.upsert(fxRate))

  def rates(currency: CurrencyCode): UIO[List[FxRate]] =
    database.connectWithoutUser(ExchangeRateRepository.history(currency, 90))

  def lock: UIO[Option[LedgerLock]] = database.connectWithoutUser(JournalRepository.lock)

  def setLock(lock: LedgerLock): UIO[LedgerLock] =
    database.transactWithoutUser(JournalRepository.setLock(lock))

  def clearLock: UIO[Unit] = database.transactWithoutUser(JournalRepository.clearLock)

  def trialBalance(asOf: LocalDate): UIO[TrialBalance] =
    database.transactWithoutUser(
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
  ): IO[LedgerError, ProfitAndLoss] =
    ZIO.fromEither(checkPeriod(from, to)) *>
      database.transactWithoutUser(
        FinancialReports.profitAndLoss(
          from,
          to,
          base,
          LedgerAccountRepository.list,
          JournalRepository.totalsBetween(from, to)
        )
      )

  def balanceSheet(asOf: LocalDate): UIO[BalanceSheet] =
    database.transactWithoutUser(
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
  ): IO[LedgerError, GeneralLedger] =
    ZIO.fromEither(checkPeriod(from, to)) *>
      database.transactWithoutUser {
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
