package moneystack.http.request.notification

import moneystack.model.notification.*

final case class VerifyEmailRequest(code: EmailCode)
