package moneystack.model.portfolio

import moneystack.model.KeyedEnum

/**
  * How a loan is paid back each month.
  */
enum Repayment(val key: String) derives CanEqual {

  /**
    * The same payment every month; its interest shrinks and its principal grows.
    */
  case Annuity extends Repayment("annuity")

  /**
    * The same principal every month plus the interest due, so payments shrink (straight-line
    * amortisation).
    */
  case FixedPrincipal extends Repayment("fixed_principal")

}

object Repayment extends KeyedEnum[Repayment] { def key(a: Repayment) = a.key }
