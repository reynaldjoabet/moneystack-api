package moneystack.model

import java.time.Instant

/**
  * All data of a user is being deleted, since this moment.
  */
final case class UserDeletion(requestedAt: Instant)
