package moneystack.model.accounting

import java.time.Instant

import moneystack.model.{Email, Title}
import moneystack.model.money.CurrencyCode

/**
  * A customer or vendor. Documents are issued in the contact's currency.
  */
final case class Contact(
    id: ContactId,
    kind: ContactKind,
    name: Title,
    email: Option[Email],
    currency: CurrencyCode,
    active: Boolean,
    createdAt: Instant
)
