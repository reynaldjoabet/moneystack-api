package moneystack.model.portfolio

import java.time.{Instant, LocalDate}
import java.util.UUID

import moneystack.model.money.{CurrencyCode, FxTable}
import moneystack.model.money.FxQuote
import moneystack.model.text.Title

class ActivityReplaySuite extends munit.FunSuite {

  private val usd       = CurrencyCode.USD
  private val eur       = CurrencyCode.EUR
  private val accountId = InvestmentAccountId.assume(UUID.randomUUID())
  private val other     = InvestmentAccountId.assume(UUID.randomUUID())

  private def asset(symbol: String, currency: CurrencyCode) =
    Asset(
      AssetId.assume(UUID.randomUUID()),
      Symbol.assume(symbol),
      Title.assume(symbol),
      AssetKind.Equity,
      currency,
      Instant.EPOCH,
      shared = true
    )

  private val aapl = asset("AAPL", usd)
  private val sap  = asset("SAP.DE", eur)

  private def context(fxQuotes: List[FxQuote] = Nil, quotes: List[Quote] = Nil) =
    ActivityReplay.ReplayContext(
      List(aapl, sap).map(a => a.id -> a).toMap,
      PriceTable(quotes),
      FxTable(fxQuotes),
      usd
    )

  private var seq = 0L

  private def activity(
      activityType: ActivityType,
      day: Int,
      asset: Option[Asset] = None,
      quantity: String | Null = null,
      price: String | Null = null,
      amount: String | Null = null,
      fee: String = "0",
      currency: CurrencyCode = usd,
      external: Boolean = false,
      counterAccountId: Option[InvestmentAccountId] = None
  ): Activity = {
    seq += 1
    Activity(
      ActivityId.assume(UUID.randomUUID()),
      accountId,
      asset.map(_.id),
      activityType,
      LocalDate.of(2026, 1, day),
      Option(quantity).map(BigDecimal(_)),
      Option(price).map(BigDecimal(_)),
      Option(amount).map(BigDecimal(_)),
      BigDecimal(fee),
      asset.fold(currency)(_.currency),
      external,
      counterAccountId,
      None,
      None,
      Instant.EPOCH.plusSeconds(seq)
    )
  }

  private def replay(activities: Activity*)(using
      replayContext: ActivityReplay.ReplayContext = context()
  ) =
    ActivityReplay.replay(accountId, activities.toList, replayContext)

  test("buys include fees in cost; sells are FIFO with fees netted from proceeds") {
    val book = replay(
      activity(ActivityType.Deposit, 1, amount = "10000"),
      activity(ActivityType.Buy, 2, Some(aapl), "10", "100", fee = "5"),
      activity(ActivityType.Buy, 3, Some(aapl), "10", "120"),
      activity(ActivityType.Sell, 4, Some(aapl), "15", "150", fee = "3")
    ).toOption.get

    val position = book.positions(aapl.id)
    assertEquals(position.quantity, BigDecimal(5))
    assertEquals(position.cost, BigDecimal(600)) // half of the 1,200 lot remains
    assertEquals(book.cash(usd), BigDecimal(10000 - 1005 - 1200 + 2250 - 3))
    val realized = book.disposals.map(_.realized).sum
    assertEquals(realized, BigDecimal(2247) - BigDecimal(1005) - BigDecimal(600))
    assertEquals(book.disposals.map(_.quantity), Vector(BigDecimal(10), BigDecimal(5)))
    assertEquals(book.netContribution, BigDecimal(10000))
  }

  test("overselling is rejected with the symbol and the held quantity") {
    val result = replay(
      activity(ActivityType.Buy, 2, Some(aapl), "3", "100"),
      activity(ActivityType.Sell, 3, Some(aapl), "4", "100")
    )
    result match {
      case Left(PortfolioError.InsufficientQuantity(symbol, held, req, _)) =>
        assertEquals(symbol: String, "AAPL"); assertEquals(held, BigDecimal(3));
        assertEquals(req, BigDecimal(4))
      case other => fail(s"unexpected $other")
    }
  }

  test("splits multiply quantity and keep cost") {
    val book = replay(
      activity(ActivityType.Buy, 2, Some(aapl), "10", "100"),
      activity(ActivityType.Split, 3, Some(aapl), amount = "4")
    ).toOption.get
    assertEquals(book.positions(aapl.id).quantity, BigDecimal(40))
    assertEquals(book.positions(aapl.id).cost, BigDecimal(1000))
    assertEquals(book.positions(aapl.id).lastTradePrice, Some(BigDecimal(25)))
  }

  test("foreign lots carry base cost at the acquisition-date rate") {
    given ActivityReplay.ReplayContext = context(fxQuotes =
      List(
        FxQuote(eur, usd, LocalDate.of(2026, 1, 1), BigDecimal("1.10")),
        FxQuote(eur, usd, LocalDate.of(2026, 1, 10), BigDecimal("1.20"))
      )
    )
    val book = replay(
      activity(ActivityType.Buy, 5, Some(sap), "10", "100"),
      activity(ActivityType.Sell, 15, Some(sap), "10", "100")
    ).toOption.get
    val disposal = book.disposals.head
    assertEquals(disposal.costBase, BigDecimal(1100))
    assertEquals(disposal.proceedsBase, BigDecimal(1200))
    assertEquals(disposal.realized, BigDecimal(0))
    assertEquals(disposal.realizedBase, BigDecimal(100)) // a pure currency gain
  }

  test("a missing FX rate is an error, not a silent zero") {
    assertEquals(
      replay(activity(ActivityType.Buy, 2, Some(sap), "1", "100")),
      Left(PortfolioError.MissingFxRate(eur, usd))
    )
  }

  test("income, fees and taxes move cash; only dividends and interest are income") {
    val book = replay(
      activity(ActivityType.Deposit, 1, amount = "1000"),
      activity(ActivityType.Dividend, 2, Some(aapl), amount = "30"),
      activity(ActivityType.Interest, 3, amount = "5"),
      activity(ActivityType.Fee, 4, amount = "2"),
      activity(ActivityType.Tax, 5, amount = "4"),
      activity(ActivityType.Credit, 6, amount = "10")
    ).toOption.get
    assertEquals(book.cash(usd), BigDecimal(1000 + 30 + 5 - 2 - 4 + 10))
    assertEquals(book.income.map(_.amount).sum, BigDecimal(35))
    assertEquals(book.netContribution, BigDecimal(1000)) // the credit is a rebate, not a contribution
  }

  test("transfers to a known account are internal; external ones are contributions") {
    val book = replay(
      activity(ActivityType.TransferIn, 1, amount = "500", counterAccountId = Some(other)),
      activity(ActivityType.TransferIn, 2, amount = "300", external = true),
      activity(ActivityType.TransferIn, 3, Some(aapl), "2", "100", counterAccountId = Some(other))
    ).toOption.get
    assertEquals(book.netContribution, BigDecimal(300))
    assertEquals(book.flows.size, 3)
    assertEquals(book.positions(aapl.id).cost, BigDecimal(200))
    assert(ValuationScope(Nil, Map.empty, Map.empty).isExternal(book.flows.head))
  }

  test("negative adjustments dispose at zero proceeds, booking the cost as a loss") {
    val book = replay(
      activity(ActivityType.Buy, 2, Some(aapl), "5", "10"),
      activity(ActivityType.Adjustment, 3, Some(aapl), "-5")
    ).toOption.get
    assertEquals(book.positions(aapl.id).quantity, BigDecimal(0))
    assertEquals(book.disposals.map(_.realized).sum, BigDecimal(-50))
  }

  test("validation names what is missing") {
    assert(replay(activity(ActivityType.Buy, 2, None, "1", "1")).isLeft)
    assert(replay(activity(ActivityType.Deposit, 2)).isLeft)
    val wrongCcy = activity(ActivityType.Buy, 2, Some(aapl), "1", "1").copy(currency = eur)
    assertEquals(
      ActivityReplay.validate(wrongCcy, Map(aapl.id -> aapl)),
      Left(PortfolioError.CurrencyMismatch(usd, eur))
    )
  }

  test("an open position is split at most a hundred times, and a new one starts again") {
    val boughtActivity   = activity(ActivityType.Buy, 1, Some(aapl), quantity = "10", price = "1")
    val splitActivity    = activity(ActivityType.Split, 2, Some(aapl), amount = "1")
    val sold             = activity(ActivityType.Sell, 3, Some(aapl), quantity = "10", price = "1")
    val repeatedActivity = activity(ActivityType.Buy, 4, Some(aapl), quantity = "10", price = "1")
    val laterActivity    = activity(ActivityType.Split, 5, Some(aapl), amount = "1")

    def replayed(activities: List[Activity]) =
      ActivityReplay.replay(accountId, activities, context())

    assert(replayed(boughtActivity :: List.fill(100)(splitActivity)).isRight)
    assertEquals(
      replayed(boughtActivity :: List.fill(101)(splitActivity)),
      Left(PortfolioError.InvalidActivity("split: at most 100 splits of an open position"))
    )
    assert(
      replayed(
        (boughtActivity :: List.fill(100)(splitActivity)) ++ List(
          sold,
          repeatedActivity,
          laterActivity
        )
      ).isRight
    )
  }

}
