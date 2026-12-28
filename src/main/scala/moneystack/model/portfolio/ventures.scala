package moneystack.model.portfolio

import java.time.{Instant, LocalDate}

import moneystack.model.money.{Bps, CurrencyCode}
import moneystack.model.text.{FreeText, Title}
import moneystack.model.KeyedEnum
import resourceserver.model.jose.Subject

// Private investments without a market price: a share in a fund, or in one startup through a syndicate.

/**
  * Whom one invests through, such as a syndicate or a fund manager. Its fees are what a new deal
  * starts with; a deal keeps its own.
  */
final case class VenturePlatform(
    id: VenturePlatformId,
    ownerId: Subject,
    name: Title,
    entryFeeBps: Bps,
    managementFeeBps: Bps,
    carryBps: Bps,
    hurdleBps: Bps,
    notes: Option[FreeText],
    createdAt: Instant
)

enum VentureStructure(val key: String) derives CanEqual {

  case SingleCompany extends VentureStructure("single_company")
  case MultiCompany  extends VentureStructure("multi_company")

}

object VentureStructure extends KeyedEnum[VentureStructure] { def key(a: VentureStructure) = a.key }

/**
  * One investment, which starts with `principal` and `entryFee` paid on `investmentDate`.
  *
  * @param carryBps
  *   the part of the profit that the manager takes
  * @param hurdleBps
  *   what the investor earns in a year before the manager takes a part
  * @param managementFeeBps
  *   for the record, like `expectedExit`: nothing is calculated with them
  */
final case class VentureDeal(
    id: VentureDealId,
    ownerId: Subject,
    platformId: Option[VenturePlatformId],
    name: Title,
    structure: VentureStructure,
    targetCompany: Option[Title],
    currency: CurrencyCode,
    principal: BigDecimal,
    entryFee: BigDecimal,
    investmentDate: LocalDate,
    expectedExit: Option[LocalDate],
    managementFeeBps: Bps,
    carryBps: Bps,
    hurdleBps: Bps,
    notes: Option[FreeText],
    createdAt: Instant
)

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

/**
  * What happened to a deal after the first payment.
  *
  * @param amount
  *   before the manager's part
  * @param manualCarry
  *   the manager's part, if it differs from the one that is worked out
  */
final case class VentureEvent(
    id: VentureEventId,
    dealId: VentureDealId,
    kind: VentureEventKind,
    date: LocalDate,
    amount: Option[BigDecimal],
    valueAfter: Option[BigDecimal],
    manualCarry: Option[BigDecimal],
    notes: Option[FreeText],
    createdAt: Instant
)

enum VentureStatus(val key: String) derives CanEqual {

  case Outstanding extends VentureStatus("outstanding")
  case PartialExit extends VentureStatus("partial_exit")
  case FullyExited extends VentureStatus("fully_exited")
  case WrittenOff  extends VentureStatus("written_off")

}

object VentureStatus extends KeyedEnum[VentureStatus] { def key(a: VentureStatus) = a.key }
