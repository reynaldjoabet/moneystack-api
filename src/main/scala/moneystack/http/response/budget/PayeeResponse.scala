package moneystack.http.response.budget

import moneystack.model.budget.{CategoryId, Payee, PayeeId}
import moneystack.model.Title

/**
  * A [[Payee]] without its owner, who is always the caller.
  */
final case class PayeeResponse(
    id: PayeeId,
    name: Title,
    aliases: List[String],
    defaultCategoryId: Option[CategoryId]
)

object PayeeResponse {

  def from(payee: Payee): PayeeResponse = PayeeResponse(
    id = payee.id,
    name = payee.name,
    aliases = payee.aliases,
    defaultCategoryId = payee.defaultCategoryId
  )

}
