package moneystack.model.budget

/**
  * Why a transaction can't become a transfer; `key` names the reason in responses.
  */
enum NotATransfer(val key: String) derives CanEqual {

  case NotFound          extends NotATransfer("not_found")
  case AlreadyTransfer   extends NotATransfer("already_transfer")
  case SameBudgetAccount extends NotATransfer("same_account")

  /**
    * Only for a bulk change: nobody has said what arrives in the other currency.
    */
  case OtherCurrency extends NotATransfer("other_currency")
  case HasSplits     extends NotATransfer("has_splits")

  /**
    * It is a refund, or a purchase with one.
    */
  case Refund extends NotATransfer("refund")

  /**
    * It pays a recurring transaction or counts toward an objective, which a transfer would lose.
    */
  case Linked extends NotATransfer("linked")

}
