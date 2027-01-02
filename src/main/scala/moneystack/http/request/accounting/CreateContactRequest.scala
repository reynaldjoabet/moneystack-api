package moneystack.http.request.accounting

import moneystack.model.{Email, Title}
import moneystack.model.accounting.*
import moneystack.model.money.CurrencyCode

final case class CreateContactRequest(
    kind: ContactKind,
    name: Title,
    email: Option[Email],
    currency: Option[CurrencyCode]
) {

  def toNewContact: NewContact = NewContact(
    kind = kind,
    name = name,
    email = email,
    currency = currency
  )

}
