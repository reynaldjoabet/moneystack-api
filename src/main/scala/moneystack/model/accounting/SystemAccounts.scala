package moneystack.model.accounting

import moneystack.model.Title

object SystemAccounts {

  val Cash = SystemAccount(AccountCode("1000"), Title("Cash"), AccountType.Cash)
  val Bank = SystemAccount(AccountCode("1010"), Title("Bank account"), AccountType.Bank)

  val Receivables = SystemAccount(
    AccountCode("1100"),
    Title("Accounts receivable"),
    AccountType.AccountsReceivable
  )

  val InputTax = SystemAccount(
    AccountCode("1150"),
    Title("Input tax recoverable"),
    AccountType.OtherCurrentAsset
  )

  val Inventory = SystemAccount(AccountCode("1300"), Title("Inventory"), AccountType.Inventory)

  val Payables =
    SystemAccount(AccountCode("2000"), Title("Accounts payable"), AccountType.AccountsPayable)

  val TaxPayable =
    SystemAccount(AccountCode("2100"), Title("Sales tax payable"), AccountType.TaxPayable)

  val OwnersEquity =
    SystemAccount(AccountCode("3000"), Title("Owner's equity"), AccountType.Equity)

  val OpeningBalanceEquity =
    SystemAccount(AccountCode("3900"), Title("Opening balance equity"), AccountType.Equity)

  val Sales = SystemAccount(AccountCode("4200"), Title("Sales"), AccountType.Income)

  val ProcessingFees =
    SystemAccount(AccountCode("5000"), Title("Payment processing fees"), AccountType.CostOfSales)

  val InventoryAdjustments =
    SystemAccount(AccountCode("5100"), Title("Inventory adjustments"), AccountType.CostOfSales)

  val CostOfGoodsSold =
    SystemAccount(AccountCode("5200"), Title("Cost of goods sold"), AccountType.CostOfSales)

  val GeneralExpenses =
    SystemAccount(AccountCode("6000"), Title("General & administrative"), AccountType.Expense)

  val ExchangeGainLoss =
    SystemAccount(AccountCode("7000"), Title("Exchange gain or loss"), AccountType.OtherExpense)

  val all: List[SystemAccount] = List(
    Cash,
    Bank,
    Receivables,
    InputTax,
    Inventory,
    Payables,
    TaxPayable,
    OwnersEquity,
    OpeningBalanceEquity,
    Sales,
    ProcessingFees,
    InventoryAdjustments,
    CostOfGoodsSold,
    GeneralExpenses,
    ExchangeGainLoss
  )

}
