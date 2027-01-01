package moneystack.repository

/**
  * A request with a key that was done before.
  *
  * @param status
  *   of its answer. None while it is not answered, and for ever when the server stopped in between
  * @param answer
  *   None when it was too large to keep
  */
final case class StoredRequest(hash: Array[Byte], status: Option[Int], answer: Option[Array[Byte]])
