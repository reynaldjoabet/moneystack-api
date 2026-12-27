package moneystack.model.profile

import zio.json.JsonCodec

import io.github.iltotore.iron.zioJson.given
import moneystack.model.{ClientId, Scope}
import moneystack.model.jose.Subject

/**
  * What this API knows about the caller.
  */
final case class Profile(subject: Subject, client: ClientId, scope: Option[Scope]) derives JsonCodec
