package moneystack.model.portfolio

import java.time.LocalDate

import scala.collection.immutable.{SortedSet, TreeMap}

import moneystack.model.money.CurrencyCode
import moneystack.model.text.Title

/**
  * Value of a scope at the end of `date`, in base currency. `flow` is that day's external flow.
  */
final case class DailyValue(
    date: LocalDate,
    investments: BigDecimal,
    cash: BigDecimal,
    total: BigDecimal,
    costBasis: BigDecimal,
    netContribution: BigDecimal,
    flow: BigDecimal
)

/**
  * A position as of a date. Market values fall back to the last trade price, then to cost (`priced =
  * false`).
  */
final case class HoldingView(
    assetId: AssetId,
    symbol: Symbol,
    name: Title,
    kind: AssetKind,
    currency: CurrencyCode,
    quantity: BigDecimal,
    averageCost: BigDecimal,
    price: BigDecimal,
    priced: Boolean,
    marketValue: BigDecimal,
    marketValueBase: BigDecimal,
    costBase: BigDecimal,
    unrealizedBase: BigDecimal,
    unrealizedPct: Option[BigDecimal],
    weightPct: BigDecimal,
    accounts: List[InvestmentAccountId]
)

/**
  * What a valuation covers: accounts plus their activities or balance snapshots.
  */
final case class Scope(
    accounts: List[InvestmentAccount],
    activities: Map[InvestmentAccountId, List[Activity]],
    snapshots: Map[InvestmentAccountId, List[BalanceSnapshot]]
) {

  val ids: Set[InvestmentAccountId] = accounts.map(_.id).toSet

  /**
    * A transfer is a flow unless its other side is inside the scope.
    */
  def counts(flow: Flow): Boolean = !(flow.transfer && flow.counterAccount.exists(ids.contains))

}

object Valuation {

  private def round2(x: BigDecimal) = x.setScale(2, BigDecimal.RoundingMode.HALF_EVEN)

  /**
    * Market price of a position on `date`, and whether it came from a quote.
    */
  def priceOf(pos: Position, context: Engine.Context, date: LocalDate): (BigDecimal, Boolean) =
    context.prices.close(pos.assetId, date) match {
      case Some(p) => (p, true)
      case None    => (pos.lastTradePrice.orElse(pos.averageCost).getOrElse(BigDecimal(0)), false)
    }

  /**
    * Daily values from `from` to `to`. History before `from` is replayed for books and flows, but
    * not valued.
    */
  def series(
      scope: Scope,
      context: Engine.Context,
      from: LocalDate,
      to: LocalDate
  ): Either[PortfolioError, List[DailyValue]] =
    on(
      scope,
      context,
      SortedSet.from(Iterator.iterate(from)(_.plusDays(1)).takeWhile(!_.isAfter(to)))
    )

  /**
    * The values on `dates` only. Between them, just the days on which something happened are
    * replayed. A date's `flow` is still that of its own day.
    */
  def on(
      scope: Scope,
      context: Engine.Context,
      dates: SortedSet[LocalDate]
  ): Either[PortfolioError, List[DailyValue]] = {
    val tracked  = scope.accounts.filter(_.tracking == Tracking.Activities)
    val balanced = scope.accounts.filter(_.tracking == Tracking.Balances)
    val byDay    = tracked
      .map(a => a.id -> Engine.ordered(scope.activities.getOrElse(a.id, Nil)).groupBy(_.date))
      .toMap
    val snaps = balanced
      .map(a => a.id -> TreeMap.from(scope.snapshots.getOrElse(a.id, Nil).map(s => s.date -> s)))
      .toMap
    val eventful = (byDay.values.flatMap(_.keys) ++ snaps.values.flatMap(_.keys))
      .filter(day => dates.lastOption.exists(!day.isAfter(_)))

    if (eventful.isEmpty) Right(Nil)
    else {
      val days = (dates ++ eventful).toList

      type State = (Map[InvestmentAccountId, Book], BigDecimal, List[DailyValue])
      val init: State = (tracked.map(a => a.id -> Book.empty(a.id)).toMap, BigDecimal(0), Nil)

      days
        .foldLeft[Either[PortfolioError, State]](Right(init)) { (acc, day) =>
          acc.flatMap { case (books, contributed, dailyValues) =>
            for {
              stepped <- tracked.foldLeft[Either[PortfolioError, Map[InvestmentAccountId, Book]]](
                           Right(books)
                         ) { (booksSoFar, investmentAccount) =>
                           booksSoFar.flatMap { m =>
                             byDay(investmentAccount.id)
                               .getOrElse(day, Nil)
                               .foldLeft[Either[PortfolioError, Book]](
                                 Right(m(investmentAccount.id))
                               )((b, a) => b.flatMap(Engine.step(_, a, context)))
                               .map(m.updated(investmentAccount.id, _))
                           }
                         }
              openBooks = stepped.values.toList
              reported  = dates(day)
              // Only a book that changed today has new flows.
              changedBooks = openBooks.filter(b => b ne books(b.accountId))
              todayFlow    = changedBooks
                            .flatMap(b => b.flows.drop(books(b.accountId).flows.size))
                            .filter(scope.counts)
                            .map(_.amountBase)
                            .sum
              invested <- if (reported) positionsValue(openBooks, context, day)
                          else Right((BigDecimal(0), BigDecimal(0)))
              cash <- if (reported) cashValue(openBooks, context, day) else Right(BigDecimal(0))
              // A snapshot on a day not asked for still changes what was contributed.
              balances <-
                if (reported || snaps.values.exists(_.contains(day)))
                  balancedValue(balanced, snaps, context, day)
                else Right((BigDecimal(0), BigDecimal(0)))
              (balValue, balFlow) = balances
              flow                = todayFlow + balFlow
              updatedDailyValues  =
                if (reported)
                  DailyValue(
                    day,
                    round2(invested._1 + balValue),
                    round2(cash),
                    round2(invested._1 + cash + balValue),
                    round2(invested._2),
                    round2(contributed + flow),
                    round2(flow)
                  ) :: dailyValues
                else dailyValues
            } yield (stepped, contributed + flow, updatedDailyValues)
          }
        }
        .map(_._3.reverse)
    }
  }

  private def positionsValue(
      books: List[Book],
      context: Engine.Context,
      day: LocalDate
  ): Either[PortfolioError, (BigDecimal, BigDecimal)] =
    books
      .flatMap(_.openPositions)
      .foldLeft[Either[PortfolioError, (BigDecimal, BigDecimal)]](
        Right((BigDecimal(0), BigDecimal(0)))
      ) { (acc, pos) =>
        for {
          sum <- acc
          mv  <-
            context.fx.convert(
              pos.quantity * priceOf(pos, context, day)._1,
              pos.currency,
              context.base,
              day
            )
        } yield (sum._1 + mv, sum._2 + pos.costBase)
      }

  private def cashValue(
      books: List[Book],
      context: Engine.Context,
      day: LocalDate
  ): Either[PortfolioError, BigDecimal] =
    books
      .flatMap(_.cash.toList)
      .foldLeft[Either[PortfolioError, BigDecimal]](Right(BigDecimal(0))) {
        case (acc, (ccy, amt)) =>
          acc.flatMap(sum => context.fx.convert(amt, ccy, context.base, day).map(sum + _))
      }

  /**
    * Latest snapshot value of balance accounts, and the change in invested amount on snapshot days.
    */
  private def balancedValue(
      investmentAccounts: List[InvestmentAccount],
      snaps: Map[InvestmentAccountId, TreeMap[LocalDate, BalanceSnapshot]],
      context: Engine.Context,
      day: LocalDate
  ): Either[PortfolioError, (BigDecimal, BigDecimal)] =
    investmentAccounts.foldLeft[Either[PortfolioError, (BigDecimal, BigDecimal)]](
      Right((BigDecimal(0), BigDecimal(0)))
    ) { (acc, a) =>
      val series                = snaps(a.id)
      val latestBalanceSnapshot = series.rangeTo(day).lastOption.map(_._2)
      val flow                  = series
        .get(day)
        .map { s =>
          s.invested - series.rangeUntil(day).lastOption.map(_._2.invested).getOrElse(BigDecimal(0))
        }
        .getOrElse(BigDecimal(0))
      for {
        sum   <- acc
        value <-
          context.fx.convert(
            latestBalanceSnapshot.map(_.balance).getOrElse(BigDecimal(0)),
            a.currency,
            context.base,
            day
          )
        f <- context.fx.convert(flow, a.currency, context.base, day)
      } yield (sum._1 + value, sum._2 + f)
    }

  /**
    * Open positions across `books`, merged per asset and valued on `asOf`.
    */
  def holdings(
      books: List[Book],
      context: Engine.Context,
      asOf: LocalDate
  ): Either[PortfolioError, List[HoldingView]] = {
    val byAsset = books.flatMap(b => b.openPositions.map(b.accountId -> _)).groupBy(_._2.assetId)
    byAsset.toList
      .foldLeft[Either[PortfolioError, List[HoldingView]]](Right(Nil)) {
        case (acc, (assetId, held)) =>
          val asset  = context.assets(assetId)
          val merged = Position.of(
            assetId,
            asset.currency,
            held.flatMap(_._2.lots).toVector,
            held.flatMap(_._2.lastTradePrice).lastOption
          )
          val (price, priced) = priceOf(merged, context, asOf)
          val marketValue     = merged.quantity * price
          for {
            holdingViews <- acc
            mvBase       <- context.fx.convert(marketValue, asset.currency, context.base, asOf)
          } yield HoldingView(
            assetId,
            asset.symbol,
            asset.name,
            asset.kind,
            asset.currency,
            merged.quantity,
            merged.averageCost.getOrElse(BigDecimal(0)),
            price,
            priced,
            round2(marketValue),
            round2(mvBase),
            round2(merged.costBase),
            round2(mvBase - merged.costBase),
            Option.when(merged.costBase != 0)(
              ((mvBase - merged.costBase) / merged.costBase * 100).setScale(
                4,
                BigDecimal.RoundingMode.HALF_EVEN
              )
            ),
            BigDecimal(0),
            held.map(_._1).distinct
          ) :: holdingViews
      }
      .map { holdings =>
        val total = holdings.map(_.marketValueBase).sum
        holdings
          .map(h =>
            h.copy(weightPct =
              if (total == 0) BigDecimal(0)
              else (h.marketValueBase / total * 100).setScale(4, BigDecimal.RoundingMode.HALF_EVEN)
            )
          )
          .sortBy(-_.marketValueBase)
      }
  }

}
