package moneystack.http.response.accounting

import moneystack.http.request.accounting.NewDocument
import moneystack.model.accounting.*

final case class DraftView(draft: Draft, document: NewDocument)
