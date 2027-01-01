package moneystack.http.request.budget

import moneystack.model.budget.*

/**
  * What the one in the address becomes part of.
  */
final case class MergeCategoryRequest(into: CategoryId)
