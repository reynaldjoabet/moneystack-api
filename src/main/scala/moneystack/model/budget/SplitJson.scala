package moneystack.model.budget

import zio.json.*

import io.github.iltotore.iron.zioJson.given

/**
  * Splits as JSON, in requests and in the trash. `tags` and `refundOf` may be left out.
  */
object SplitJson {
  given JsonCodec[Split] = DeriveJsonCodec.gen[Split]
}
