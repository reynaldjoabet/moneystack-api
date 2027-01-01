package moneystack.service.portfolio

import java.time.LocalDate
import java.util.UUID

import zio.*
import zio.test.*

import moneystack.http.request.portfolio.{
  CreateVentureDealRequest,
  CreateVentureEventRequest,
  CreateVenturePlatformRequest,
  NetWorthExclusions
}
import moneystack.model.error.PortfolioError
import moneystack.model.money.{Bps, CurrencyCode, FxQuote}
import moneystack.model.portfolio.*
import moneystack.model.Title
import moneystack.testkit.{PortfolioServices, TestServices}
import resourceserver.model.jose.Subject

/**
  * Private investments over Postgres, and in the net worth.
  */
object VentureSpec extends ZIOSpecDefault {

  given CanEqual[VentureDeal, VentureDeal]   = CanEqual.derived
  given CanEqual[VentureEvent, VentureEvent] = CanEqual.derived

  private val usd                        = CurrencyCode.USD
  private def date(month: Int, day: Int) = LocalDate.of(2026, month, day)
  private def newUser                    = Subject.assume(UUID.randomUUID().toString)

  private val module = ZIO.service[PortfolioServices]

  private def newDeal(currency: CurrencyCode = usd) = CreateVentureDealRequest(
    None,
    Title("Fund"),
    VentureStructure.MultiCompany,
    None,
    currency,
    BigDecimal(10_000),
    None,
    None,
    date(1, 10),
    None,
    None,
    Some(Bps(2_000)),
    None,
    None
  )

  private def event(
      kind: VentureEventKind,
      date: LocalDate,
      amount: Option[Int] = None,
      valueAfter: Option[Int] = None,
      manualCarry: Option[Int] = None
  ) = CreateVentureEventRequest(
    kind,
    date,
    amount.map(BigDecimal(_)),
    valueAfter.map(BigDecimal(_)),
    manualCarry.map(BigDecimal(_)),
    None
  )

  private def isInvalid(portfolioError: PortfolioError) = portfolioError match {
    case PortfolioError.InvalidInput(_) => true
    case _                              => false
  }

  private def isImpossible(portfolioError: PortfolioError) = portfolioError match {
    case PortfolioError.ImpossibleVentureEvents(_) => true
    case _                                         => false
  }

  def spec = suite("Ventures")(
    test("a deal starts with the fees of its platform, and keeps them without it") {
      val (testUser, you) = (newUser, newUser)
      for {
        ventures        <- module.map(_.ventures)
        venturePlatform <- ventures.createPlatform(
                             testUser,
                             CreateVenturePlatformRequest(
                               Title("Syndicate"),
                               Some(Bps(500)),
                               Some(Bps(200)),
                               Some(Bps(1_500)),
                               None,
                               None
                             )
                           )
        onPlatform = newDeal().copy(platformId = Some(venturePlatform.id))
        inherited <- ventures.createDeal(testUser, onPlatform.copy(carryBps = None))
        own       <- ventures.createDeal(testUser, onPlatform.copy(entryFee = Some(BigDecimal(7))))
        refused   <- ventures.createDeal(you, onPlatform).flip
        notYours  <- ventures.deletePlatform(you, venturePlatform.id).flip
        _         <- ventures.deletePlatform(testUser, venturePlatform.id)
        after     <- ventures.deal(testUser, inherited.id, date(6, 1))
        platforms <- ventures.platforms(testUser)
      } yield assertTrue(
        inherited.entryFee == BigDecimal(500),
        inherited.carryBps == Bps(1_500),
        inherited.managementFeeBps == Bps(200),
        inherited.hurdleBps == Bps(0),
        own.entryFee == BigDecimal(7),
        own.carryBps == Bps(2_000),
        refused == PortfolioError.VenturePlatformNotFound(venturePlatform.id),
        notYours == PortfolioError.VenturePlatformNotFound(venturePlatform.id),
        after.deal == inherited.copy(platformId = None),
        platforms.isEmpty
      )
    },
    test("events are stored, and refused when they are incomplete or could not have happened") {
      val testUser = newUser
      import VentureEventKind.*
      val incomplete = List(
        event(CapitalCall, date(2, 1)),
        event(Distribution, date(2, 1), amount = Some(0)),
        event(Fee, date(2, 1), amount = Some(-1)),
        event(Fee, date(2, 1), amount = Some(1), valueAfter = Some(1)),
        event(Exit, date(2, 1), amount = Some(1)),
        event(Valuation, date(2, 1)),
        event(Valuation, date(2, 1), amount = Some(1), valueAfter = Some(1)),
        event(Writedown, date(2, 1), valueAfter = Some(-1)),
        event(CapitalRefund, date(2, 1), amount = Some(5), manualCarry = Some(1)),
        event(Distribution, date(2, 1), amount = Some(5), manualCarry = Some(6)),
        event(Distribution, date(2, 1), amount = Some(5), manualCarry = Some(-1))
      )
      for {
        ventures    <- module.map(_.ventures)
        ventureDeal <- ventures.createDeal(testUser, newDeal())
        add          = ventures.addEvent(testUser, ventureDeal.id, _)
        refused     <- ZIO.foreach(incomplete)(add(_).flip)
        early       <- add(event(Valuation, date(1, 9), valueAfter = Some(1))).flip
        call        <- add(event(CapitalCall, date(2, 1), amount = Some(2_000)))
        tooMuch     <- add(event(CapitalRefund, date(3, 1), amount = Some(12_001))).flip
        refund      <- add(event(CapitalRefund, date(3, 1), amount = Some(11_000)))
        // The refund would then be more than what was paid in
        needed  <- ventures.deleteEvent(testUser, ventureDeal.id, call.id).flip
        details <- ventures.deal(testUser, ventureDeal.id, date(6, 1))
        _       <- ventures.deleteEvent(testUser, ventureDeal.id, refund.id)
        _       <- ventures.deleteEvent(testUser, ventureDeal.id, call.id)
        gone    <- ventures.deleteEvent(testUser, ventureDeal.id, call.id).flip
        empty   <- ventures.deal(testUser, ventureDeal.id, date(6, 1))
      } yield assertTrue(
        refused.forall(isInvalid),
        isImpossible(early),
        isImpossible(tooMuch),
        isImpossible(needed),
        details.events.map(_.event) == List(call, refund),
        details.metrics.costBasis == BigDecimal(1_000),
        gone == PortfolioError.VentureEventNotFound(call.id),
        empty.events.isEmpty
      )
    },
    test("of many refunds at the same moment, only what was paid in comes back") {
      val testUser = newUser
      for {
        ventures    <- module.map(_.ventures)
        ventureDeal <- ventures.createDeal(testUser, newDeal())
        refund       = event(VentureEventKind.CapitalRefund, date(2, 1), amount = Some(4_000))
        results     <-
          ZIO.foreachPar(1 to 20)(_ => ventures.addEvent(testUser, ventureDeal.id, refund).either)
        details <- ventures.deal(testUser, ventureDeal.id, date(6, 1))
      } yield assertTrue(
        results.count(_.isRight) == 2,
        details.metrics.costBasis == BigDecimal(2_000)
      )
    },
    test("bad deals and platforms are refused") {
      val testUser = newUser
      for {
        ventures <- module.map(_.ventures)
        refused  <- ZIO.foreach(
                     List(
                       newDeal().copy(principal = BigDecimal(0)),
                       newDeal().copy(entryFee = Some(BigDecimal(-1))),
                       newDeal().copy(carryBps = Some(Bps(10_001))),
                       newDeal().copy(expectedExit = Some(date(1, 9)))
                     )
                   )(ventures.createDeal(testUser, _).flip)
        platform <-
          ventures
            .createPlatform(
              testUser,
              CreateVenturePlatformRequest(Title("P"), None, None, None, Some(Bps(10_001)), None)
            )
            .flip
        deals <- ventures.deals(testUser, date(6, 1))
      } yield assertTrue(refused.forall(isInvalid), isInvalid(platform), deals.isEmpty)
    },
    test("a deal counts in the net worth of its owner, in their currency, unless it is left out") {
      val (testUser, you) = (newUser, newUser)
      val chf             = CurrencyCode("CHF")
      val without         = NetWorthExclusions.none.copy(ventures = true)
      for {
        services    <- module
        _           <- services.portfolio.addFxRates(List(FxQuote(chf, usd, date(1, 1), BigDecimal(2))))
        ventureDeal <- services.ventures.createDeal(testUser, newDeal(chf))
        _           <- services.ventures.addEvent(
               testUser,
               ventureDeal.id,
               event(VentureEventKind.Valuation, date(2, 15), valueAfter = Some(12_000))
             )
        _ <- services.ventures.addEvent(
               testUser,
               ventureDeal.id,
               event(
                 VentureEventKind.Exit,
                 date(4, 2),
                 amount = Some(15_000),
                 valueAfter = Some(0)
               )
             )
        march   <- services.netWorth.netWorthOn(testUser, date(3, 1), usd)
        left    <- services.netWorth.netWorthOn(testUser, date(3, 1), usd, without)
        yours   <- services.netWorth.netWorthOn(you, date(3, 1), usd)
        history <- services.netWorth.history(testUser, date(1, 1), date(4, 30), usd)
        none    <- services.netWorth.history(testUser, date(1, 1), date(4, 30), usd, without)
        before  <- services.netWorth.netWorthOn(testUser, date(1, 9), usd)
      } yield assertTrue(
        march.assets.map(line => (line.id.toString, line.kind, line.value)) ==
          List((ventureDeal.id.value.toString, "venture", BigDecimal(24_000))),
        march.netWorth == BigDecimal(24_000),
        left.netWorth == BigDecimal(0),
        yours.netWorth == BigDecimal(0),
        before.assets.isEmpty,
        history.map(_.otherAssets.toInt) == List(20_000, 24_000, 24_000, 0),
        none.forall(_.netWorth == BigDecimal(0))
      )
    }
  ).provideShared(TestServices.portfolio) @@ TestAspect.withLiveClock

}
