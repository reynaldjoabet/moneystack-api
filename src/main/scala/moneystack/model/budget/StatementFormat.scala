package moneystack.model.budget

import moneystack.model.KeyedEnum

enum StatementFormat(val key: String) derives CanEqual {

  case Csv extends StatementFormat("csv")

  /**
    * Also what some banks call QFX.
    */
  case Ofx extends StatementFormat("ofx")
  case Qif extends StatementFormat("qif")

}

object StatementFormat extends KeyedEnum[StatementFormat] { def key(a: StatementFormat) = a.key }
