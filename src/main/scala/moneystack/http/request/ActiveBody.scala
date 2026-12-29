package moneystack.http.request

import zio.json.{DeriveJsonDecoder, JsonDecoder}

/**
  * Switches something on or off.
  */
final case class ActiveBody(active: Boolean)

object ActiveBody {

  given JsonDecoder[ActiveBody] = DeriveJsonDecoder.gen[ActiveBody]

}
