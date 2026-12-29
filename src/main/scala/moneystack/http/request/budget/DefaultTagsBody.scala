package moneystack.http.request.budget

import moneystack.model.budget.*

final case class DefaultTagsBody(tags: List[TagId], applyToExisting: Option[Boolean])
