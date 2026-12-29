package moneystack.model.budget

import moneystack.model.KeyedEnum

enum TextField(val key: String) derives CanEqual {

  case Title extends TextField("title")
  case Note  extends TextField("note")

}

object TextField extends KeyedEnum[TextField] { def key(a: TextField) = a.key }
