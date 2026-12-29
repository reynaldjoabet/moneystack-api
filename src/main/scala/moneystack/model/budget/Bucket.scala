package moneystack.model.budget

import moneystack.model.KeyedEnum

enum Bucket(val key: String) derives CanEqual {

  case Day   extends Bucket("day")
  case Week  extends Bucket("week")
  case Month extends Bucket("month")

}

object Bucket extends KeyedEnum[Bucket] { def key(a: Bucket) = a.key }
