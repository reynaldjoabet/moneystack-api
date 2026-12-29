package moneystack.model.portfolio

import moneystack.model.KeyedEnum

/**
  * How an account is valued: `Activities` replays its activities against quotes; `Balances` reads
  * the latest manual balance snapshot (savings books and other accounts tracked by statement
  * balance).
  */
enum Tracking(val key: String) derives CanEqual {

  case Activities extends Tracking("activities")
  case Balances   extends Tracking("balances")

}

object Tracking extends KeyedEnum[Tracking] { def key(a: Tracking) = a.key }
