package moneystack.http

import zio.json.{DeriveJsonDecoder, JsonDecoder}

/**
  * Switches something on or off.
  */
final case class ActiveBody(active: Boolean)

object ActiveBody {

  given JsonDecoder[ActiveBody] = DeriveJsonDecoder.gen[ActiveBody]

}
