package moneystack.http.request.accounting

import moneystack.model.accounting.*
import moneystack.model.money.Bps
import moneystack.model.Title

final case class CreateTaxRateRequest(code: TaxCode, name: Title, rateBps: Bps) {

  def toNewTaxRate: NewTaxRate = NewTaxRate(
    code = code,
    name = name,
    rateBps = rateBps
  )

}
