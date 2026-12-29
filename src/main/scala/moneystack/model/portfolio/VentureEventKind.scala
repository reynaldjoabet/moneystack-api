package moneystack.model.portfolio

import moneystack.model.KeyedEnum

/**
  * @param hasAmount
  *   whether money moves
  * @param hasValue
  *   whether it says what the deal is worth afterwards
  */
enum VentureEventKind(val key: String, val hasAmount: Boolean, val hasValue: Boolean)
    derives CanEqual {

  /**
    * More money that was paid in.
    */
  case CapitalCall extends VentureEventKind("capital_call", true, false)

  /**
    * Money that came back because it was not needed.
    */
  case CapitalRefund extends VentureEventKind("capital_refund", true, false)

  /**
    * A fee that was paid on top.
    */
  case Fee extends VentureEventKind("fee", true, false)

  /**
    * Money paid out while the deal goes on.
    */
  case Distribution extends VentureEventKind("distribution", true, false)

  /**
    * Money paid out for a sale, of all of it if the value afterwards is 0.
    */
  case Exit extends VentureEventKind("exit", true, true)

  /**
    * What the manager says it is worth.
    */
  case Valuation extends VentureEventKind("valuation", false, true)

  /**
    * A loss of value. The deal is written off if the value afterwards is 0.
    */
  case Writedown extends VentureEventKind("writedown", false, true)

  /**
    * Whether the manager takes a part of the profit in it.
    */
  def hasCarry: Boolean = this == Distribution || this == Exit

}

object VentureEventKind extends KeyedEnum[VentureEventKind] { def key(a: VentureEventKind) = a.key }
