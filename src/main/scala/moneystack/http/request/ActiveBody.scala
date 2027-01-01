package moneystack.http.request

/**
  * Switches something on or off.
  */
final case class ActiveBody(active: Boolean)

object ActiveBody {

  given RequestDecoder[ActiveBody] = RequestDecoder.derived[ActiveBody]

}
