package moneystack.http.response.accounting

import moneystack.model.accounting.*

final case class RunReport(issued: List[DocumentId], failed: List[(RecurringDocumentId, String)])
