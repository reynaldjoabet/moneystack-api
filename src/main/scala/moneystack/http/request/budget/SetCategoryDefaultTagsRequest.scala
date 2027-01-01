package moneystack.http.request.budget

import moneystack.model.budget.*

final case class SetCategoryDefaultTagsRequest(tags: List[TagId], applyToExisting: Option[Boolean])
