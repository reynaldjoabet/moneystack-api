package moneystack.http.response.accounting

import moneystack.http.request.accounting.SaveDocumentRequest
import moneystack.model.accounting.*

final case class DraftView(draft: Draft, document: SaveDocumentRequest)
