package moneystack.model.portfolio

import moneystack.model.KeyedEnum

enum VentureStructure(val key: String) derives CanEqual {

  case SingleCompany extends VentureStructure("single_company")
  case MultiCompany  extends VentureStructure("multi_company")

}

object VentureStructure extends KeyedEnum[VentureStructure] { def key(a: VentureStructure) = a.key }
