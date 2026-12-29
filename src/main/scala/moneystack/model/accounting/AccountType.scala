package moneystack.model.accounting

import zio.json.JsonCodec

import moneystack.model.EnumCodec

/**
  * Account types and the statement section each one lands in.
  */
enum AccountType(val root: RootType, val key: String) derives CanEqual {

  case Cash                  extends AccountType(RootType.Asset, "cash")
  case Bank                  extends AccountType(RootType.Asset, "bank")
  case AccountsReceivable    extends AccountType(RootType.Asset, "accounts_receivable")
  case Inventory             extends AccountType(RootType.Asset, "inventory")
  case OtherCurrentAsset     extends AccountType(RootType.Asset, "other_current_asset")
  case FixedAsset            extends AccountType(RootType.Asset, "fixed_asset")
  case NonCurrentAsset       extends AccountType(RootType.Asset, "non_current_asset")
  case AccountsPayable       extends AccountType(RootType.Liability, "accounts_payable")
  case CreditCard            extends AccountType(RootType.Liability, "credit_card")
  case TaxPayable            extends AccountType(RootType.Liability, "tax_payable")
  case OtherCurrentLiability extends AccountType(RootType.Liability, "other_current_liability")
  case LongTermLiability     extends AccountType(RootType.Liability, "long_term_liability")
  case Equity                extends AccountType(RootType.Equity, "equity")
  case Income                extends AccountType(RootType.Income, "income")
  case OtherIncome           extends AccountType(RootType.Income, "other_income")
  case CostOfSales           extends AccountType(RootType.Expense, "cost_of_sales")
  case Expense               extends AccountType(RootType.Expense, "expense")
  case OtherExpense          extends AccountType(RootType.Expense, "other_expense")

  /**
    * The side on which a positive balance accrues.
    */
  def normalBalance: Side = root match {
    case RootType.Asset | RootType.Expense                      => Side.Debit
    case RootType.Liability | RootType.Equity | RootType.Income => Side.Credit
  }

  /**
    * Accounts that money moves through: bank feeds and settlements use these.
    */
  def isMoney: Boolean = this == Cash || this == Bank || this == CreditCard

}

object AccountType {

  def parse(s: String): Either[String, AccountType] =
    values.find(_.key == s.toLowerCase).toRight(s"unknown account type: $s")

  def render(t: AccountType): String = t.key

  given JsonCodec[AccountType] = EnumCodec(render, parse)

}
