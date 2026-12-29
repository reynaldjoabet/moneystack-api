package moneystack.http.response.budget

import moneystack.model.budget.*

/**
  * `importId` names the import in the history, to undo it; a dry run, or one that added nothing,
  * has none.
  */
final case class TransactionImportReport(
    rows: Int,
    imported: Int,
    duplicates: Int,
    createdCategories: List[String],
    errors: List[String],
    importId: Option[ImportId] = None
)
