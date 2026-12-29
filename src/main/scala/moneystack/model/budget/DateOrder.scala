package moneystack.model.budget

import moneystack.model.KeyedEnum

enum DateOrder(val key: String) derives CanEqual {

  case DayFirst   extends DateOrder("dmy")
  case MonthFirst extends DateOrder("mdy")

}

object DateOrder extends KeyedEnum[DateOrder] { def key(a: DateOrder) = a.key }
