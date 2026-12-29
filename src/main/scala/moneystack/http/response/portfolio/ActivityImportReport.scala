package moneystack.http.response.portfolio

import moneystack.model.portfolio.*

/**
  * Unknown symbols in an import become new assets of the user, of kind `other`, in the row's
  * currency.
  */
final case class ActivityImportReport(
    rows: Int,
    imported: Int,
    duplicates: Int,
    createdAssets: List[Symbol],
    errors: List[String]
)
