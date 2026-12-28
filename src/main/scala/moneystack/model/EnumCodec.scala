package moneystack.model

import zio.json.JsonCodec

/**
  * The JSON of an enum whose cases are written as text, such as `"expense"` for
  * `TransactionKind.Expense`.
  */
object EnumCodec {

  /**
    * An unknown text is refused. The message does not repeat it, because it comes from the request.
    */
  def apply[A](render: A => String, parse: String => Either[String, A]): JsonCodec[A] =
    JsonCodec.string.transformOrFail(parse(_).left.map(_ => "unknown value"), render)

}
