package moneystack.model.budget

enum Action derives CanEqual {

  case SetCategory(categoryId: CategoryId)
  case AddTags(tagIds: List[TagId])
  case SetPayee(payeeId: PayeeId)
  case SetNote(mode: NoteMode, value: String)

  /**
    * Leaves the transaction out of reports and budgets, unless its author chose otherwise.
    */
  case ExcludeFromStats

}
