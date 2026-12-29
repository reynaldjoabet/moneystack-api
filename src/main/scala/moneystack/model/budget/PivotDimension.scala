package moneystack.model.budget

import moneystack.model.KeyedEnum

/**
  * What the lines or the columns of a pivot table are.
  */
enum PivotDimension(val key: String) derives CanEqual {

  case Category extends PivotDimension("category")

  /**
    * With the subcategories in it.
    */
  case ParentCategory extends PivotDimension("parent_category")
  case Payee          extends PivotDimension("payee")

  /**
    * What has several tags is under each of them.
    */
  case Tag           extends PivotDimension("tag")
  case BudgetAccount extends PivotDimension("account")
  case Month         extends PivotDimension("month")

}

object PivotDimension extends KeyedEnum[PivotDimension] { def key(a: PivotDimension) = a.key }
