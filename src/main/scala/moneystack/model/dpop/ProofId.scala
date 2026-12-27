package moneystack.model.dpop

import moneystack.model.jose.{JwkThumbprint, JwtId}

/**
  * Names one proof. The key is part of it, so that a client cannot use up the `jti` of another.
  */
final case class ProofId(key: JwkThumbprint, jti: JwtId) derives CanEqual
