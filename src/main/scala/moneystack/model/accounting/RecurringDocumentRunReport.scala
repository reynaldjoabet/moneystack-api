package moneystack.model.accounting

final case class RecurringDocumentRunReport(
    issued: List[DocumentId],
    failed: List[(RecurringDocumentId, String)]
)
