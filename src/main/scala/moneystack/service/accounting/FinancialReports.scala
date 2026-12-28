package moneystack.service.accounting

import java.time.LocalDate

import moneystack.model.accounting.*
import moneystack.model.money.{AmountMinor, CurrencyCode}
import moneystack.model.text.{FreeText, Title}

/**
  * Financial statements as pure functions over the chart of accounts and per-account totals. All
  * amounts are in the ledger's base currency.
  */
object FinancialReports {

  final case class ReportLine(
      accountId: LedgerAccountId,
      code: AccountCode,
      name: Title,
      amountMinor: AmountMinor
  )

  final case class ReportSection(lines: List[ReportLine], totalMinor: AmountMinor)

  final case class TrialBalanceLine(
      accountId: LedgerAccountId,
      code: AccountCode,
      name: Title,
      accountType: AccountType,
      debitMinor: AmountMinor,
      creditMinor: AmountMinor
  )

  final case class TrialBalance(
      asOf: LocalDate,
      currency: CurrencyCode,
      rows: List[TrialBalanceLine],
      totalDebitMinor: AmountMinor,
      totalCreditMinor: AmountMinor
  )

  final case class ProfitAndLoss(
      from: LocalDate,
      to: LocalDate,
      currency: CurrencyCode,
      income: ReportSection,
      costOfSales: ReportSection,
      grossProfitMinor: AmountMinor,
      expenses: ReportSection,
      operatingIncomeMinor: AmountMinor,
      otherIncome: ReportSection,
      otherExpenses: ReportSection,
      netIncomeMinor: AmountMinor
  )

  final case class BalanceSheet(
      asOf: LocalDate,
      currency: CurrencyCode,
      currentAssets: ReportSection,
      fixedAssets: ReportSection,
      nonCurrentAssets: ReportSection,
      totalAssetsMinor: AmountMinor,
      currentLiabilities: ReportSection,
      longTermLiabilities: ReportSection,
      totalLiabilitiesMinor: AmountMinor,
      equity: ReportSection,
      retainedEarningsMinor: AmountMinor,
      totalEquityMinor: AmountMinor,
      totalLiabilitiesAndEquityMinor: AmountMinor
  )

  final case class GeneralLedgerLine(
      entryId: JournalEntryId,
      date: LocalDate,
      reference: Option[JournalRef],
      memo: Option[FreeText],
      debitMinor: AmountMinor,
      creditMinor: AmountMinor,
      balanceMinor: AmountMinor
  )

  final case class GeneralLedgerAccount(
      accountId: LedgerAccountId,
      code: AccountCode,
      name: Title,
      openingMinor: AmountMinor,
      lines: List[GeneralLedgerLine],
      closingMinor: AmountMinor
  )

  final case class GeneralLedger(
      from: LocalDate,
      to: LocalDate,
      currency: CurrencyCode,
      accounts: List[GeneralLedgerAccount]
  )

  /**
    * Net balance of every account, placed in its debit or credit column.
    */
  def trialBalance(
      asOf: LocalDate,
      currency: CurrencyCode,
      ledgerAccounts: List[LedgerAccount],
      accountTotals: List[AccountTotals]
  ): TrialBalance = {
    val byId              = accountTotals.map(t => t.accountId -> t).toMap
    val trialBalanceLines = sorted(ledgerAccounts).flatMap { a =>
      byId.get(a.id).map(t => t.debitMinor - t.creditMinor).filter(_ != 0L).map { net =>
        TrialBalanceLine(
          a.id,
          a.code,
          a.name,
          a.accountType,
          minor(net.max(0L)),
          minor((-net).max(0L))
        )
      }
    }
    TrialBalance(
      asOf,
      currency,
      trialBalanceLines,
      trialBalanceLines.map(_.debitMinor).total,
      trialBalanceLines.map(_.creditMinor).total
    )
  }

  def profitAndLoss(
      from: LocalDate,
      to: LocalDate,
      currency: CurrencyCode,
      ledgerAccounts: List[LedgerAccount],
      accountTotals: List[AccountTotals]
  ): ProfitAndLoss = {
    val section       = sectionOf(ledgerAccounts, accountTotals)
    val incomeSection = section(Set(AccountType.Income))
    val costOfSales   = section(Set(AccountType.CostOfSales))
    val expenses      = section(Set(AccountType.Expense))
    val otherIncome   = section(Set(AccountType.OtherIncome))
    val otherExp      = section(Set(AccountType.OtherExpense))
    val gross         = incomeSection.totalMinor.minus(costOfSales.totalMinor)
    val operating     = gross.minus(expenses.totalMinor)
    val net           = operating.plus(otherIncome.totalMinor).minus(otherExp.totalMinor)
    ProfitAndLoss(
      from,
      to,
      currency,
      incomeSection,
      costOfSales,
      gross,
      expenses,
      operating,
      otherIncome,
      otherExp,
      net
    )
  }

  /**
    * Income and expense accounts are not closed into equity, so cumulative net income through
    * `asOf` appears as retained earnings. Assets always equal liabilities plus equity for a
    * balanced ledger.
    */
  def balanceSheet(
      asOf: LocalDate,
      currency: CurrencyCode,
      ledgerAccounts: List[LedgerAccount],
      accountTotals: List[AccountTotals]
  ): BalanceSheet = {
    val section = sectionOf(ledgerAccounts, accountTotals)
    import AccountType.*
    val currentAssets      = section(Set(Cash, Bank, AccountsReceivable, Inventory, OtherCurrentAsset))
    val fixedAssets        = section(Set(FixedAsset))
    val nonCurrentAssets   = section(Set(NonCurrentAsset))
    val currentLiabilities = section(
      Set(AccountsPayable, CreditCard, TaxPayable, OtherCurrentLiability)
    )
    val longTermLiabilities = section(Set(LongTermLiability))
    val equity              = section(Set(Equity))

    val retained         = minor(netIncome(ledgerAccounts, accountTotals))
    val totalAssets      = sum(currentAssets, fixedAssets, nonCurrentAssets)
    val totalLiabilities = sum(currentLiabilities, longTermLiabilities)
    val totalEquity      = equity.totalMinor.plus(retained)

    BalanceSheet(
      asOf,
      currency,
      currentAssets,
      fixedAssets,
      nonCurrentAssets,
      totalAssets,
      currentLiabilities,
      longTermLiabilities,
      totalLiabilities,
      equity,
      retained,
      totalEquity,
      totalLiabilities.plus(totalEquity)
    )
  }

  /**
    * Per-account activity with a running balance in the account's normal direction. `opening` holds
    * totals up to the day before `from`.
    */
  def generalLedger(
      from: LocalDate,
      to: LocalDate,
      currency: CurrencyCode,
      ledgerAccounts: List[LedgerAccount],
      opening: List[AccountTotals],
      generalLedgerPostings: List[GeneralLedgerPosting]
  ): GeneralLedger = {
    val openingById         = opening.map(t => t.accountId -> t).toMap
    val postingsByAccountId = generalLedgerPostings.groupBy(_.accountId)

    val ledgers = sorted(ledgerAccounts).flatMap { a =>
      val open = openingById
        .get(a.id)
        .fold(0L)(t => Ledger.balance(a.accountType, t.debitMinor, t.creditMinor))
      val accountPostings = postingsByAccountId.getOrElse(a.id, Nil)
      if (open == 0L && accountPostings.isEmpty) None
      else {
        val (closing, generalLedgerLines) =
          accountPostings.foldLeft((open, Vector.empty[GeneralLedgerLine])) {
            case ((bal, linesSoFar), r) =>
              val amount          = r.baseAmountMinor.value // into the Long running balance, as Ledger.balance works
              val (debit, credit) = if (r.side == Side.Debit) (amount, 0L) else (0L, amount)
              val next            = bal + Ledger.balance(a.accountType, debit, credit)
              (
                next,
                linesSoFar :+ GeneralLedgerLine(
                  r.entryId,
                  r.date,
                  r.reference,
                  r.memo,
                  minor(debit),
                  minor(credit),
                  minor(next)
                )
              )
          }
        Some(
          GeneralLedgerAccount(
            a.id,
            a.code,
            a.name,
            minor(open),
            generalLedgerLines.toList,
            minor(closing)
          )
        )
      }
    }
    GeneralLedger(from, to, currency, ledgers)
  }

  /**
    * Income less expenses across all accounts, from `accountTotals`.
    */
  def netIncome(ledgerAccounts: List[LedgerAccount], accountTotals: List[AccountTotals]): Long = {
    val byId = accountTotals.map(t => t.accountId -> t).toMap
    ledgerAccounts.foldLeft(0L) { (acc, a) =>
      val bal =
        byId.get(a.id).fold(0L)(t => Ledger.balance(a.accountType, t.debitMinor, t.creditMinor))
      a.accountType.root match {
        case RootType.Income  => acc + bal
        case RootType.Expense => acc - bal
        case _                => acc
      }
    }
  }

  private def sectionOf(ledgerAccounts: List[LedgerAccount], accountTotals: List[AccountTotals])(
      types: Set[AccountType]
  ): ReportSection = {
    val byId  = accountTotals.map(t => t.accountId -> t).toMap
    val lines = sorted(ledgerAccounts).filter(a => types.contains(a.accountType)).flatMap { a =>
      byId
        .get(a.id)
        .map(t => Ledger.balance(a.accountType, t.debitMinor, t.creditMinor))
        .filter(_ != 0L)
        .map(bal => ReportLine(a.id, a.code, a.name, minor(bal)))
    }
    ReportSection(lines, lines.map(_.amountMinor).total)
  }

  private def sorted(ledgerAccounts: List[LedgerAccount]): List[LedgerAccount] =
    ledgerAccounts.sortBy(_.code.value: String)

  private def sum(sections: ReportSection*): AmountMinor = sections.map(_.totalMinor).total

  private def minor(l: Long): AmountMinor = AmountMinor.assume(l)

}
