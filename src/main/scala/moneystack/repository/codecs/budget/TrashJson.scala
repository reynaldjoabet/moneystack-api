package moneystack.repository.codecs.budget

import zio.json.*

import io.github.iltotore.iron.zioJson.given
import moneystack.model.budget.*

/**
  * A whole transaction as JSON, as the trash keeps it. Trash is kept for 30 days, so it can hold
  * transactions from before a field was added: give a new field a default.
  */
object TrashJson {

  import SplitJson.given
  import io.github.iltotore.iron.jsoniter.given
  import moneystack.model.JsonCodecs
  import JsonCodecs.keyed
  import com.github.plokhotnyuk.jsoniter_scala.core.JsonValueCodec

  given JsonValueCodec[Transaction] = JsonCodecs.stored[Transaction]

  given JsonCodec[Transaction] = DeriveJsonCodec.gen[Transaction]

}
