package moneystack.model.accounting

import moneystack.model.money.PriceMinor

final case class NewAllocation(documentId: DocumentId, amountMinor: PriceMinor)
