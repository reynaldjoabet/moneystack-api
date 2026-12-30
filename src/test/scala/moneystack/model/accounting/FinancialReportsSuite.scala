package moneystack.model.accounting

import java.time.{Instant, LocalDate}
import java.util.UUID

import moneystack.model.money.{AmountMinor, CurrencyCode}
import moneystack.model.Title

class FinancialReportsSuite extends munit.FunSuite {

  private val usd = CurrencyCode.USD
  private val jan = LocalDate.of(2026, 1, 1)
  private val dec = LocalDate.of(2026, 12, 31)

  private def ledgerAccount(code: String, accountType: AccountType): LedgerAccount =
    LedgerAccount(
      LedgerAccountId.assume(UUID.randomUUID()),
      AccountCode.assume(code),
      Title.assume(s"acct $code"),
      accountType,
      usd,
      None,
      active = true,
      Instant.EPOCH
    )

  private val cash       = ledgerAccount("1000", AccountType.Cash)
  private val receivable = ledgerAccount("1100", AccountType.AccountsReceivable)
  private val laptop     = ledgerAccount("1500", AccountType.FixedAsset)
  private val payable    = ledgerAccount("2000", AccountType.AccountsPayable)
  private val loan       = ledgerAccount("2500", AccountType.LongTermLiability)
  private val capital    = ledgerAccount("3000", AccountType.Equity)
  private val revenue    = ledgerAccount("4000", AccountType.Income)
  private val interest   = ledgerAccount("4900", AccountType.OtherIncome)
  private val fees       = ledgerAccount("5000", AccountType.CostOfSales)
  private val rent       = ledgerAccount("6000", AccountType.Expense)
  private val fxLoss     = ledgerAccount("7000", AccountType.OtherExpense)
  private val unused     = ledgerAccount("6999", AccountType.Expense)

  private val chart =
    List(
      rent,
      cash,
      receivable,
      laptop,
      payable,
      loan,
      capital,
      revenue,
      interest,
      fees,
      fxLoss,
      unused
    )

  /**
    * A small, balanced year: (debit account, credit account, amount).
    */
  private val postings = List(
    (cash, capital, 50_000L),      // owner invests
    (cash, loan, 20_000L),         // borrow
    (laptop, payable, 3_000L),     // buy equipment on credit
    (cash, revenue, 12_000L),      // cash sales
    (receivable, revenue, 4_000L), // sales on account
    (fees, cash, 600L),            // processing fees
    (rent, cash, 9_000L),          // rent
    (cash, interest, 150L),        // interest earned
    (fxLoss, cash, 50L),           // fx loss
    (payable, cash, 1_000L)        // pay down supplier
  )

  private val totals: List[AccountTotals] = {
    val legs = postings.flatMap { case (dr, cr, amount) =>
      List((dr.id, amount, 0L), (cr.id, 0L, amount))
    }
    legs
      .groupMapReduce((accountId, _, _) => accountId)((_, debit, credit) => (debit, credit)) {
        case ((debit, credit), (nextDebit, nextCredit)) => (debit + nextDebit, credit + nextCredit)
      }
      .map { case (id, (d, c)) => AccountTotals(id, d, c) }
      .toList
  }

  private def minor(amount: AmountMinor): Long = amount.value

  test("trial balance debits equal credits and skips empty accounts") {
    val trialBalance = FinancialReports.trialBalance(dec, usd, chart, totals)
    assertEquals(minor(trialBalance.totalDebitMinor), minor(trialBalance.totalCreditMinor))
    assertEquals(
      trialBalance.rows.map(_.code.value: String),
      trialBalance.rows.map(_.code.value: String).sorted
    )
    assert(!trialBalance.rows.exists(_.accountId == unused.id))
    val cashRow = trialBalance.rows.find(_.accountId == cash.id).get
    assertEquals(
      minor(cashRow.debitMinor),
      50_000L + 20_000L + 12_000L - 600L - 9_000L + 150L - 50L - 1_000L
    )
    assertEquals(minor(cashRow.creditMinor), 0L)
  }

  test("profit and loss computes gross, operating and net income") {
    val profitAndLoss = FinancialReports.profitAndLoss(jan, dec, usd, chart, totals)
    assertEquals(minor(profitAndLoss.income.totalMinor), 16_000L)
    assertEquals(minor(profitAndLoss.costOfSales.totalMinor), 600L)
    assertEquals(minor(profitAndLoss.grossProfitMinor), 15_400L)
    assertEquals(minor(profitAndLoss.expenses.totalMinor), 9_000L)
    assertEquals(minor(profitAndLoss.operatingIncomeMinor), 6_400L)
    assertEquals(minor(profitAndLoss.otherIncome.totalMinor), 150L)
    assertEquals(minor(profitAndLoss.otherExpenses.totalMinor), 50L)
    assertEquals(minor(profitAndLoss.netIncomeMinor), 6_500L)
  }

  test("balance sheet balances with net income as retained earnings") {
    val balanceSheet = FinancialReports.balanceSheet(dec, usd, chart, totals)
    assertEquals(minor(balanceSheet.retainedEarningsMinor), 6_500L)
    assertEquals(minor(balanceSheet.fixedAssets.totalMinor), 3_000L)
    assertEquals(minor(balanceSheet.currentLiabilities.totalMinor), 2_000L)
    assertEquals(minor(balanceSheet.longTermLiabilities.totalMinor), 20_000L)
    assertEquals(minor(balanceSheet.totalEquityMinor), 56_500L)
    assertEquals(
      minor(balanceSheet.totalAssetsMinor),
      minor(balanceSheet.totalLiabilitiesAndEquityMinor)
    )
  }

  test("general ledger carries opening balance and running totals") {
    val entry                                   = JournalEntryId.assume(UUID.randomUUID())
    def row(side: Side, amount: Long, day: Int) =
      GeneralLedgerPosting(
        entry,
        LocalDate.of(2026, 2, day),
        None,
        None,
        cash.id,
        side,
        AmountMinor.assume(amount)
      )

    val opening               = List(AccountTotals(cash.id, 1_000L, 200L))
    val generalLedgerPostings =
      List(row(Side.Debit, 500, 3), row(Side.Credit, 300, 9), row(Side.Credit, 1_200, 20))
    val generalLedger = FinancialReports.generalLedger(
      LocalDate.of(2026, 2, 1),
      LocalDate.of(2026, 2, 28),
      usd,
      chart,
      opening,
      generalLedgerPostings
    )

    assertEquals(generalLedger.accounts.map(_.accountId), List(cash.id))
    val cashGl = generalLedger.accounts.head
    assertEquals(minor(cashGl.openingMinor), 800L)
    assertEquals(cashGl.lines.map(l => minor(l.balanceMinor)), List(1_300L, 1_000L, -200L))
    assertEquals(minor(cashGl.closingMinor), -200L)
  }

}
