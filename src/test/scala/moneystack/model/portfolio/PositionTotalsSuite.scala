package moneystack.model.portfolio

import java.time.{Instant, LocalDate}
import java.util.UUID

import scala.collection.immutable.SortedSet
import scala.util.chaining.scalaUtilChainingOps
import scala.util.Random

import moneystack.model.money.{CurrencyCode, FxQuote, FxTable}
import moneystack.model.Title
import resourceserver.model.jose.Subject

/**
  * Random histories (a fixed seed each): the running totals of a position against its lots, and the
  * values on a few dates against the daily ones.
  */
class PositionTotalsSuite extends munit.FunSuite {

  private val usd   = CurrencyCode.USD
  private val eur   = CurrencyCode.EUR
  private val start = LocalDate.of(2024, 1, 1)
  private val last  = start.plusDays(400)

  private def uuid(random: Random) = UUID(random.nextLong(), random.nextLong())

  private def generate(seed: Int): (ValuationScope, ReplayContext) = {
    val random = Random(seed)
    val assets = List(usd, usd, eur, eur).zipWithIndex.map((currency, i) =>
      Asset(
        AssetId.assume(uuid(random)),
        Symbol.assume(s"S$i"),
        Title.assume(s"S$i"),
        AssetKind.Equity,
        currency,
        Instant.EPOCH,
        shared = true
      )
    )
    val owner              = Subject.assume(uuid(random).toString)
    val investmentAccounts =
      List(Tracking.Activities, Tracking.Activities, Tracking.Balances).map(tracking =>
        InvestmentAccount(
          InvestmentAccountId.assume(uuid(random)),
          owner,
          Title("Account"),
          AccountKind.Brokerage,
          tracking,
          if (tracking == Tracking.Balances) eur else usd,
          None,
          true,
          Instant.EPOCH
        )
      )
    val ids                          = investmentAccounts.map(_.id)
    def number(max: Int, scale: Int) = BigDecimal(1L + random.nextInt(max), scale)
    def pick[A](from: List[A])       = from(random.nextInt(from.size))
    def activity(
        investmentAccountId: InvestmentAccountId,
        i: Int,
        held: Map[AssetId, BigDecimal]
    ) = {
      val asset = pick(assets)
      val owned = held.getOrElse(asset.id, BigDecimal(0))
      // Everything held now and then, so that positions close and open again
      def part =
        if (random.nextInt(4) == 0) owned
        else
          (owned * random.nextInt(100) / 100)
            .setScale(4, BigDecimal.RoundingMode.DOWN)
            .max(BigDecimal(1, 4))
      val activityType = random.nextInt(20) match {
        case n if n < 8                => ActivityType.Buy
        case n if n < 13 && owned >= 1 => ActivityType.Sell
        case 13 if owned >= 1          => ActivityType.TransferOut
        case 14 if owned >= 1          => ActivityType.Adjustment
        case 15                        => ActivityType.TransferIn
        case 16                        => ActivityType.Split
        case 17                        => ActivityType.Dividend
        case 18                        => ActivityType.Withdrawal
        case _                         => ActivityType.Deposit
      }
      val (quantity, after) = activityType match {
        case ActivityType.Buy | ActivityType.TransferIn =>
          val bought = number(500000, 4)
          (Some(bought), owned + bought)
        case ActivityType.Sell | ActivityType.TransferOut =>
          val sold = part
          (Some(sold), owned - sold)
        case ActivityType.Adjustment =>
          val lost = part
          (Some(-lost), owned - lost)
        case _ => (None, owned)
      }
      val ratio  = pick(List("2", "3", "0.5", "1.5")).pipe(BigDecimal(_))
      val amount = activityType match {
        case ActivityType.Split => Some(ratio)
        case _                  => Some(number(100000, 2))
      }
      val foundActivity = Activity(
        ActivityId.assume(uuid(random)),
        investmentAccountId,
        Some(asset.id).filter(_ =>
          activityType != ActivityType.Deposit && activityType != ActivityType.Withdrawal
        ),
        activityType,
        start.plusDays(i.toLong * 380 / 300),
        quantity,
        Some(number(20000, 2)),
        amount,
        number(500, 2),
        asset.currency,
        random.nextBoolean(),
        Option.when(random.nextBoolean())(pick(ids)),
        None,
        None,
        Instant.EPOCH.plusSeconds(i.toLong)
      )
      val now = if (activityType == ActivityType.Split) owned * ratio else after
      (foundActivity, held.updated(asset.id, now))
    }
    val activities = ids
      .take(2)
      .map { id =>
        val (accountActivities, _) = (0 until 300)
          .foldLeft((Vector.empty[Activity], Map.empty[AssetId, BigDecimal])) {
            case ((allActivities, held), i) =>
              val (nextActivity, now) = activity(id, i, held)
              (allActivities :+ nextActivity, now)
          }
        id -> accountActivities.toList
      }
      .toMap
    val snapshots = Map(
      ids.last -> List(3, 90, 200, 390).map(day =>
        BalanceSnapshot(ids.last, start.plusDays(day.toLong), number(900000, 2), number(900000, 2))
      )
    )
    // The last asset has no price, so that its last trade counts
    val quotes = assets.init.flatMap(asset =>
      (20 to 400 by 7).map(day => Quote(asset.id, start.plusDays(day.toLong), number(20000, 2)))
    )
    val fxQuotes =
      (0 to 400 by 11).toList.map(day =>
        FxQuote(eur, usd, start.plusDays(day.toLong), number(20000, 4))
      )
    (
      ValuationScope(investmentAccounts, activities, snapshots),
      ReplayContext(
        assets.map(a => a.id -> a).toMap,
        PriceTable(quotes),
        FxTable(fxQuotes),
        usd
      )
    )
  }

  private def close(actual: BigDecimal, expected: BigDecimal, what: String) =
    assert((actual - expected).abs < BigDecimal("1e-20"), s"$what: $actual instead of $expected")

  test("a position's totals are those of its lots after every activity") {
    (1 to 20).foreach { seed =>
      val (valuationScope, replayContext) = generate(seed)
      valuationScope.activities.foreach { (investmentAccountId, activities) =>
        val books = ActivityReplay
          .ordered(activities)
          .scanLeft(Book.empty(investmentAccountId))((book, activity) =>
            ActivityReplay
              .applyActivity(book, activity, replayContext)
              .fold(error => fail(s"seed $seed: $error"), identity)
          )
        books.flatMap(_.positions.values).foreach { position =>
          close(position.quantity, position.lots.map(_.quantity).sum, s"quantity, seed $seed")
          close(position.cost, position.lots.map(_.cost).sum, s"cost, seed $seed")
          close(position.costBase, position.lots.map(_.costBase).sum, s"base cost, seed $seed")
          assert(position.lots.forall(_.quantity > 0), s"an empty lot stayed, seed $seed")
        }
        assert(books.exists(_.positions.values.exists(_.lots.isEmpty)), "no position ever closed")
      }
    }
  }

  private def round2(amount: BigDecimal) = amount.setScale(2, BigDecimal.RoundingMode.HALF_EVEN)

  test("a day is worth what each position and each cash balance is worth by itself") {
    (1 to 20).foreach { seed =>
      val (valuationScope, replayContext) = generate(seed)
      val daily                           = Valuation.dailyValues(valuationScope, replayContext, start, last).toOption.get
      daily.filter(_.date.getDayOfMonth % 5 == 0).foreach { dailyValue =>
        val day                                                = dailyValue.date
        def inBase(amount: BigDecimal, currency: CurrencyCode) =
          replayContext.fx.convertOpt(amount, currency, usd, day).get
        val books = valuationScope.activities.toList.map((investmentAccountId, activities) =>
          ActivityReplay
            .replay(investmentAccountId, activities.filter(!_.date.isAfter(day)), replayContext)
            .toOption
            .get
        )
        val positions   = books.flatMap(_.openPositions)
        val marketValue = positions
          .map(position =>
            inBase(
              position.quantity * Valuation.priceOf(position, replayContext, day).price,
              position.currency
            )
          )
          .sum
        val cash    = books.flatMap(_.cash.toList).map((currency, held) => inBase(held, currency)).sum
        val balance = valuationScope.accounts
          .flatMap(account =>
            valuationScope.snapshots
              .getOrElse(account.id, Nil)
              .filter(!_.date.isAfter(day))
              .maxByOption(_.date)
              .map(snapshot => inBase(snapshot.balance, account.currency))
          )
          .sum
        val clue = s"seed $seed, $day"
        assertEquals(dailyValue.investments, round2(marketValue + balance), clue)
        assertEquals(dailyValue.cash, round2(cash), clue)
        assertEquals(dailyValue.total, round2(marketValue + cash + balance), clue)
        assertEquals(dailyValue.costBasis, round2(positions.map(_.costBase).sum), clue)
        assertEquals(
          Valuation.totalOn(valuationScope, books, replayContext, day),
          Right(dailyValue.total),
          clue
        )
      }
    }
  }

  test("the values on a few dates are those of the daily series") {
    (1 to 20).foreach { seed =>
      val (valuationScope, replayContext) = generate(seed)
      val daily                           = Valuation.dailyValues(valuationScope, replayContext, start, last).toOption.get
      val dates                           = SortedSet.from((0L to 400L by 30L).map(start.plusDays))
      assertEquals(
        Valuation.dailyValuesOn(valuationScope, replayContext, dates),
        Right(daily.filter(value => dates(value.date))),
        s"seed $seed"
      )
    }
  }

}
