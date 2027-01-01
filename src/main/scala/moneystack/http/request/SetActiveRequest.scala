package moneystack.http.request

/**
  * Switches something on or off.
  */
final case class SetActiveRequest(active: Boolean)

object SetActiveRequest {

  given RequestDecoder[SetActiveRequest] = RequestDecoder.derived[SetActiveRequest]

}
