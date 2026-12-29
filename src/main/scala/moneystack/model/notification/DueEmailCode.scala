package moneystack.model.notification

import moneystack.model.Email
import resourceserver.model.jose.Subject

/**
  * A code to send, reserved as a [[DueDelivery]].
  */
final case class DueEmailCode(userId: Subject, attempts: Int, email: Email, code: EmailCode)
