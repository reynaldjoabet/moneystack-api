package moneystack.http.request.accounting

import moneystack.model.accounting.*
import moneystack.model.money.Bps
import moneystack.model.Title

final case class NewTaxRate(code: TaxCode, name: Title, rateBps: Bps)
