package moneystack.model.portfolio

import moneystack.model.KeyedEnum

enum VentureStatus(val key: String) derives CanEqual {

  case Outstanding extends VentureStatus("outstanding")
  case PartialExit extends VentureStatus("partial_exit")
  case FullyExited extends VentureStatus("fully_exited")
  case WrittenOff  extends VentureStatus("written_off")

}

object VentureStatus extends KeyedEnum[VentureStatus] { def key(a: VentureStatus) = a.key }
