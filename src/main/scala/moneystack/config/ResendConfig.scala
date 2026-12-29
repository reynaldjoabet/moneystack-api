package moneystack.config

import zio.Config

import moneystack.model.Email

/**
  * @param from
  *   an address of a domain that was verified at Resend
  */
final case class ResendConfig(apiKey: Config.Secret, from: Email)
