package moneystack.repository

import java.time.Instant

import zio.Ref

import moneystack.model.RequestKey
import resourceserver.model.jose.Subject

/**
  * A request that is to be done only once.
  *
  * @param hash
  *   SHA-256 of what it asks for, to notice a key that is used for two different things
  * @param isClaimed
  *   whether a transaction has stored the key
  */
final case class KeyedRequest(
    user: Subject,
    key: RequestKey,
    hash: Array[Byte],
    startedAt: Instant,
    isClaimed: Ref[Boolean],
    accounting: Boolean
)
