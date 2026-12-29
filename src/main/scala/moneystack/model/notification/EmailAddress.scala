package moneystack.model.notification

import moneystack.model.Email

/**
  * @param verified
  *   whether the user has shown that they get what is sent there. Until then nothing is, except the
  *   code
  */
final case class EmailAddress(email: Email, verified: Boolean) derives CanEqual
