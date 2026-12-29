package moneystack.model.budget

import moneystack.model.KeyedEnum

enum Recurrence(val key: String) derives CanEqual {

  case Daily   extends Recurrence("daily")
  case Weekly  extends Recurrence("weekly")
  case Monthly extends Recurrence("monthly")
  case Yearly  extends Recurrence("yearly")

  /**
    * One fixed window from `startDate` to `endDate`.
    */
  case Custom extends Recurrence("custom")

}

object Recurrence extends KeyedEnum[Recurrence] { def key(a: Recurrence) = a.key }
