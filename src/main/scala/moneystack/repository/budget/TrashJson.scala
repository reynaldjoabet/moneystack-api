package moneystack.repository.budget

import zio.json.*

import io.github.iltotore.iron.zioJson.given
import moneystack.model.budget.*
import moneystack.model.EnumCodec

/**
  * A whole transaction as JSON, as the trash keeps it. Trash is kept for 30 days, so it can hold
  * transactions from before a field was added: give a new field a default.
  */
object TrashJson {

  import RuleJson.given
  import SplitJson.given

  given JsonCodec[CategorySource] = EnumCodec(CategorySource.render, CategorySource.parse)
  given JsonCodec[Transaction]    = DeriveJsonCodec.gen[Transaction]

}
