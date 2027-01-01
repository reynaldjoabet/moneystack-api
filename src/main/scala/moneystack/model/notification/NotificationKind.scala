package moneystack.model.notification

import moneystack.model.KeyedEnum

enum NotificationKind(val key: String) derives CanEqual {

  /**
    * A recurring transaction is due soon.
    */
  case PaymentReminder extends NotificationKind("payment_reminder")

  /**
    * Somebody wants to share an account.
    */
  case Invitation extends NotificationKind("invitation")

  /**
    * An asset reached the price that the user waits for.
    */
  case PriceAlert extends NotificationKind("price_alert")

  /**
    * A bank connection stopped working.
    */
  case BankConnection extends NotificationKind("bank_connection")

  /**
    * Somebody deleted all their data, and with it the accounts that they shared with this user.
    */
  case SharedAccountsDeleted extends NotificationKind("shared_accounts_deleted")

}

object NotificationKind extends KeyedEnum[NotificationKind] { def key(a: NotificationKind) = a.key }
