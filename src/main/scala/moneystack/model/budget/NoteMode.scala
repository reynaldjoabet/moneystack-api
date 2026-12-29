package moneystack.model.budget

import moneystack.model.KeyedEnum

enum NoteMode(val key: String) derives CanEqual {

  case Replace extends NoteMode("replace")
  case Append  extends NoteMode("append")
  case Prepend extends NoteMode("prepend")

}

object NoteMode extends KeyedEnum[NoteMode] { def key(a: NoteMode) = a.key }
