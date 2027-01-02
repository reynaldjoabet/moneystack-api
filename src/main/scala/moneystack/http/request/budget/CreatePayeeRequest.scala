package moneystack.http.request.budget

import moneystack.model.budget.*
import moneystack.model.Title

final case class CreatePayeeRequest(
    name: Title,
    aliases: Option[List[String]],
    defaultCategoryId: Option[CategoryId]
) {

  def newPayee: NewPayee = NewPayee(
    name = name,
    aliases = aliases,
    defaultCategoryId = defaultCategoryId
  )

}
