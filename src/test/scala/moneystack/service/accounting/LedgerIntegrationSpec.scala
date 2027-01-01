package moneystack.service.accounting

import java.time.LocalDate
import java.util.UUID

import zio.*
import zio.test.*

import moneystack.http.request.accounting.{CreateLedgerAccountRequest, PostJournalEntryRequest}
import moneystack.model.{FreeText, Title}
import moneystack.model.accounting.*
import moneystack.model.error.LedgerError
import moneystack.model.money.{CurrencyCode, PriceMinor}
import moneystack.testkit.{AccountingServices, TestServices}
import resourceserver.model.jose.Subject

/**
  * The ledger over Postgres: balanced postings, reversals once, rates, locks and statements.
  */
object LedgerIntegrationSpec extends ZIOSpecDefault {

  private def date(month: Int, day: Int) = LocalDate.of(2026, month, day)
  private def price(value: Long)         = PriceMinor.assume(value)

  private def debit(systemAccount: SystemAccount, amount: Long) =
    JournalLine(systemAccount.id, Side.Debit, price(amount), None)

  private def credit(systemAccount: SystemAccount, amount: Long) =
    JournalLine(systemAccount.id, Side.Credit, price(amount), None)

  private def draft(date: LocalDate, journalLine: JournalLine*) =
    PostJournalEntryRequest(date, None, None, CurrencyCode.USD, None, journalLine.toList)

  /**
    * The acting accountant.
    */
  private val accountant = Subject.assume(UUID.randomUUID().toString)

  private val ledger = ZIO.serviceWith[AccountingServices](_.ledger)

  private def capital(on: LocalDate, minor: Long) =
    draft(on, debit(SystemAccounts.Cash, minor), credit(SystemAccounts.OwnersEquity, minor))

  def spec = suite("accounting ledger, over Postgres")(
    test("bootstrap creates the system chart and is idempotent") {
      for {
        ledger         <- ledger
        _              <- ledger.bootstrap
        ledgerAccounts <- ledger.accounts
      } yield assertTrue(
        ledgerAccounts.map(_.id).toSet == SystemAccounts.all.map(_.id).toSet,
        ledgerAccounts.size == SystemAccounts.all.size
      )
    },
    test("posts, reverses once, and keeps the trial balance balanced") {
      for {
        ledger               <- ledger
        journalEntry         <- ledger.post(capital(date(1, 5), 50_000), accountant)
        reversalJournalEntry <- ledger.reverse(journalEntry.header.id, date(1, 6), accountant)
        repeatedLedgerError  <- ledger.reverse(journalEntry.header.id, date(1, 7), accountant).flip
        trialBalance         <- ledger.trialBalance(date(12, 31))
      } yield assertTrue(
        reversalJournalEntry.lines.map(_.side) == journalEntry.lines.map(_.side.opposite),
        repeatedLedgerError == LedgerError.AlreadyReversed(
          journalEntry.header.id,
          reversalJournalEntry.header.id
        ),
        (trialBalance.totalDebitMinor.value: Long) == (trialBalance.totalCreditMinor.value: Long),
        !trialBalance.rows.exists(_.accountId == SystemAccounts.OwnersEquity.id)
      )
    },
    test("refused: reversing one entry from many requests at once; exactly one reversal") {
      for {
        ledger       <- ledger
        journalEntry <- ledger.post(capital(date(1, 5), 1_000), accountant)
        results      <- ZIO.foreachPar(1 to 8)(_ =>
                     ledger.reverse(journalEntry.header.id, date(1, 6), accountant).either
                   )
      } yield assertTrue(
        results.count(_.isRight) == 1,
        results.collect { case Left(err) => err }.forall {
          case LedgerError.AlreadyReversed(id, _) => id == journalEntry.header.id
          case _                                  => false
        }
      )
    },
    test("foreign-currency entries use the stored rate on or before the entry date") {
      for {
        ledger <- ledger
        _      <- ledger.setRate(
               FxRate(CurrencyCode.EUR, date(2, 1), ExchangeRate.assume(BigDecimal("1.1")))
             )
        _ <- ledger.setRate(
               FxRate(CurrencyCode.EUR, date(2, 10), ExchangeRate.assume(BigDecimal("1.2")))
             )
        journalEntry <-
          ledger.post(capital(date(2, 9), 1_000).copy(currency = CurrencyCode.EUR), accountant)
        missingLedgerError <-
          ledger.post(capital(date(1, 31), 1).copy(currency = CurrencyCode.EUR), accountant).flip
      } yield assertTrue(
        journalEntry.header.exchangeRate.value == BigDecimal("1.1"),
        journalEntry.lines.map(_.baseAmountMinor.value: Long) == List(1_100L, 1_100L),
        missingLedgerError == LedgerError.MissingExchangeRate(CurrencyCode.EUR, date(1, 31))
      )
    },
    test("refused: an unbalanced entry and one on an unknown account") {
      val unknown = LedgerAccountId.assume(UUID.randomUUID())
      for {
        ledger     <- ledger
        unbalanced <- ledger
                        .post(
                          draft(
                            date(4, 1),
                            debit(SystemAccounts.Cash, 10),
                            credit(SystemAccounts.OwnersEquity, 9)
                          ),
                          accountant
                        )
                        .flip
        refusedLedgerError <- ledger
                                .post(
                                  draft(
                                    date(4, 1),
                                    debit(SystemAccounts.Cash, 10),
                                    JournalLine(unknown, Side.Credit, price(10), None)
                                  ),
                                  accountant
                                )
                                .flip
      } yield assertTrue(
        unbalanced == LedgerError.Unbalanced(10, 9),
        refusedLedgerError == LedgerError.UnknownAccount(unknown)
      )
    },
    test("period lock blocks postings except inside the reopened window") {
      for {
        ledger <- ledger
        now    <- Clock.instant
        _      <- ledger.setLock(
               LedgerLock(
                 date(5, 31),
                 Some(date(5, 1)),
                 Some(date(5, 31)),
                 FreeText("April close"),
                 accountant,
                 now
               )
             )
        locked <- ledger.post(capital(date(4, 15), 1), accountant).flip
        _      <- ledger.post(capital(date(5, 15), 1), accountant)
        _      <- ledger.clearLock
        _      <- ledger.post(capital(date(4, 15), 1), accountant)
      } yield assertTrue(locked == LedgerError.PeriodLocked(date(4, 15), date(5, 31)))
    },
    test("refused: an account code taken, also by requests at the same moment") {
      val createLedgerAccountRequest = CreateLedgerAccountRequest(
        AccountCode("1990"),
        Title("Petty cash"),
        AccountType.Cash,
        None,
        None
      )
      for {
        ledger  <- ledger
        results <-
          ZIO.foreachPar(1 to 6)(_ => ledger.createLedgerAccount(createLedgerAccountRequest).either)
      } yield assertTrue(
        results.count(_.isRight) == 1,
        results
          .collect { case Left(err) => err }
          .forall(_ == LedgerError.DuplicateAccountCode(AccountCode("1990")))
      )
    },
    test("statements: balance sheet balances, general ledger runs, P&L reflects revenue") {
      for {
        ledger <- ledger
        _      <- ledger.post(
               draft(
                 date(6, 1),
                 debit(SystemAccounts.Cash, 7_000),
                 credit(SystemAccounts.Sales, 7_000)
               ),
               accountant
             )
        _ <- ledger.post(
               draft(
                 date(6, 2),
                 debit(SystemAccounts.GeneralExpenses, 2_500),
                 credit(SystemAccounts.Cash, 2_500)
               ),
               accountant
             )
        balanceSheet            <- ledger.balanceSheet(date(12, 31))
        profitAndLoss           <- ledger.profitAndLoss(date(6, 1), date(6, 30))
        generalLedger           <- ledger.generalLedger(date(6, 1), date(6, 30), Some(SystemAccounts.Cash.id))
        badLedgerError          <- ledger.profitAndLoss(date(6, 30), date(6, 1)).flip
        cashGeneralLedgerAccount = generalLedger.accounts.head
      } yield assertTrue(
        (balanceSheet.totalAssetsMinor.value: Long) == (balanceSheet.totalLiabilitiesAndEquityMinor.value: Long),
        (profitAndLoss.netIncomeMinor.value: Long) == 4_500L,
        cashGeneralLedgerAccount.lines.map(_.balanceMinor.value: Long) == List(
          cashGeneralLedgerAccount.openingMinor.value + 7_000L,
          cashGeneralLedgerAccount.openingMinor.value + 4_500L
        ),
        badLedgerError == LedgerError.InvalidPeriod(date(6, 30), date(6, 1))
      )
    }
  ).provideLayer(TestServices.accounting) @@ TestAspect.timeout(3.minutes)

}
