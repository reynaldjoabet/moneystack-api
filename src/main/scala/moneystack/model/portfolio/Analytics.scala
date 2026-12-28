package moneystack.model.portfolio

import java.time.{LocalDate, YearMonth}

import scala.math.BigDecimal.RoundingMode

import moneystack.model.money.{CurrencyCode, FxTable}
import moneystack.model.KeyedEnum

final case class Slice(category: String, value: BigDecimal, pct: BigDecimal)

final case class CategoryDrift(
    category: String,
    value: BigDecimal,
    actualPct: BigDecimal,
    targetPct: BigDecimal,
    driftPct: BigDecimal
)

/**
  * `trade` is what to buy (positive) or sell (negative) to reach the target.
  */
final case class RebalanceTrade(
    category: String,
    current: BigDecimal,
    target: BigDecimal,
    trade: BigDecimal
)

enum RebalanceMode(val key: String) derives CanEqual {

  /**
    * Only new cash is placed, into underweight categories in proportion to their shortfall.
    */
  case BuyOnly extends RebalanceMode("buy_only")

  /**
    * Buys and sells to land exactly on target.
    */
  case Full extends RebalanceMode("full")

}

object RebalanceMode extends KeyedEnum[RebalanceMode] { def key(a: RebalanceMode) = a.key }

final case class IncomeSummary(
    total: BigDecimal,
    dividends: BigDecimal,
    interest: BigDecimal,
    byMonth: List[(YearMonth, BigDecimal)],
    byAsset: List[(AssetId, BigDecimal)],
    trailingTwelveMonths: BigDecimal
)

final case class LimitProgress(
    limit: ContributionLimit,
    from: LocalDate,
    to: LocalDate,
    contributed: BigDecimal,
    remaining: BigDecimal,
    usedPct: BigDecimal
)

object Analytics {

  private def money(x: BigDecimal) = x.setScale(2, RoundingMode.HALF_EVEN)

  private def pct(part: BigDecimal, whole: BigDecimal) =
    if (whole.signum == 0) BigDecimal(0)
    else (part / whole * 100).setScale(4, RoundingMode.HALF_EVEN)

  val AssetKindTaxonomy = "asset_kind"
  val CurrencyTaxonomy  = "currency"
  val CashCategory      = "Cash"
  val Unclassified      = "Unclassified"

  /**
    * Splits holdings (and cash) by a taxonomy. `asset_kind` and `currency` are built in; others use
    * the assets' weighted classifications, with any unweighted remainder going to "Unclassified".
    */
  def allocation(
      holdings: List[HoldingView],
      cash: BigDecimal,
      taxonomy: String,
      classifications: List[Classification]
  ): List[Slice] = {
    val byAsset = classifications.filter(_.taxonomy.value == taxonomy).groupBy(_.assetId)
    val parts   = holdings.flatMap { h =>
      taxonomy match {
        case AssetKindTaxonomy => List(h.kind.key -> h.marketValueBase)
        case CurrencyTaxonomy  => List((h.currency: String) -> h.marketValueBase)
        case _                 =>
          val ownClassifications = byAsset.getOrElse(h.assetId, Nil)
          val shares             = ownClassifications.map(c =>
            c.category -> h.marketValueBase * c.weightBps.value / 10_000
          )
          val rest = h.marketValueBase - shares.map(_._2).sum
          if (rest > 0) shares :+ (Unclassified -> rest) else shares
      }
    } ++ Option.when(cash.signum != 0)(CashCategory -> cash)
    val total = parts.map(_._2).sum
    parts
      .groupMapReduce(_._1)(_._2)(_ + _)
      .toList
      .map { case (k, v) => Slice(k, money(v), pct(v, total)) }
      .sortBy(s => -s.value)
  }

  def validateTargets(targets: List[(String, Int)]): Either[PortfolioError, Unit] =
    if (targets.isEmpty) Right(())
    else if (targets.map(_._1).distinct.size != targets.size)
      Left(PortfolioError.InvalidTargets("each category may appear once"))
    else if (targets.map(_._2).sum != 10_000)
      Left(
        PortfolioError.InvalidTargets(
          s"weights must sum to 10000 bps, got ${targets.map(_._2).sum}"
        )
      )
    else Right(())

  def drift(slices: List[Slice], targets: List[AllocationTarget]): List[CategoryDrift] = {
    val total  = slices.map(_.value).sum
    val actual = slices.map(s => s.category -> s.value).toMap
    val wanted = targets
      .map(targetPct => (targetPct.category: String) -> BigDecimal(targetPct.weightBps.value) / 100)
      .toMap
    (actual.keySet ++ wanted.keySet).toList.sorted.map { c =>
      val actualPct = pct(actual.getOrElse(c, BigDecimal(0)), total)
      val targetPct = wanted.getOrElse(c, BigDecimal(0)).setScale(4)
      CategoryDrift(
        c,
        actual.getOrElse(c, BigDecimal(0)),
        actualPct,
        targetPct,
        actualPct - targetPct
      )
    }
  }

  def rebalance(
      slices: List[Slice],
      targets: List[AllocationTarget],
      newCash: BigDecimal,
      rebalanceMode: RebalanceMode
  ): List[RebalanceTrade] = {
    val current: Map[String, BigDecimal] = slices.map(s => s.category -> s.value).toMap
    val total                            = current.values.sum + newCash
    val goal                             = targets.map(t => (t.category: String) -> total * t.weightBps.value / 10_000).toMap
    val categories                       = (current.keySet ++ goal.keySet).toList.sorted
    rebalanceMode match {
      case RebalanceMode.Full =>
        categories.map(c =>
          RebalanceTrade(
            c,
            money(current.getOrElse(c, BigDecimal(0))),
            money(goal.getOrElse(c, BigDecimal(0))),
            money(goal.getOrElse(c, BigDecimal(0)) - current.getOrElse(c, BigDecimal(0)))
          )
        )
      case RebalanceMode.BuyOnly =>
        val shortfall = categories
          .map(c =>
            c -> (goal.getOrElse(c, BigDecimal(0)) - current.getOrElse(c, BigDecimal(0))).max(0)
          )
          .toMap
        val need = shortfall.values.sum
        categories.map { c =>
          val trade = if (need.signum == 0) BigDecimal(0) else newCash * shortfall(c) / need
          RebalanceTrade(
            c,
            money(current.getOrElse(c, BigDecimal(0))),
            money(goal.getOrElse(c, BigDecimal(0))),
            money(trade)
          )
        }
    }
  }

  def income(
      events: List[IncomeEvent],
      from: LocalDate,
      to: LocalDate,
      asOf: LocalDate
  ): IncomeSummary = {
    val periodEvents                   = events.filter(e => !e.date.isBefore(from) && !e.date.isAfter(to))
    def sum(events: List[IncomeEvent]) = money(events.map(_.amountBase).sum)
    IncomeSummary(
      total = sum(periodEvents),
      dividends = sum(periodEvents.filter(_.kind == ActivityType.Dividend)),
      interest = sum(periodEvents.filter(_.kind == ActivityType.Interest)),
      byMonth = periodEvents.groupBy(e => YearMonth.from(e.date)).toList.sortBy(_._1).map {
        case (m, incomeEvents) =>
          m -> sum(incomeEvents)
      },
      byAsset = periodEvents
        .flatMap(e => e.assetId.map(_ -> e))
        .groupBy(_._1)
        .toList
        .map { case (a, es) => a -> sum(es.map(_._2)) }
        .sortBy(-_._2),
      trailingTwelveMonths =
        sum(events.filter(e => e.date.isAfter(asOf.minusYears(1)) && !e.date.isAfter(asOf)))
    )
  }

  /**
    * Contributions toward a limit: deposits and external transfers into its accounts within the
    * window (the calendar year unless dates are given).
    */
  def limitProgress(
      contributionLimit: ContributionLimit,
      books: List[Book],
      fxTable: FxTable,
      base: CurrencyCode
  ): Either[PortfolioError, LimitProgress] = {
    val from      = contributionLimit.startDate.getOrElse(LocalDate.of(contributionLimit.year, 1, 1))
    val to        = contributionLimit.endDate.getOrElse(LocalDate.of(contributionLimit.year, 12, 31))
    val cashFlows = books
      .filter(b => contributionLimit.accountIds.contains(b.accountId))
      .flatMap(
        _.flows.filter(f =>
          !(f.transfer && f.counterAccount.isDefined) && f.amountBase > 0 && !f.date
            .isBefore(from) && !f.date.isAfter(to)
        )
      )
    cashFlows
      .foldLeft[Either[PortfolioError, BigDecimal]](Right(BigDecimal(0))) { (acc, f) =>
        acc.flatMap(s =>
          fxTable.convert(f.amountBase, base, contributionLimit.currency, f.date).map(s + _)
        )
      }
      .map { contributed =>
        LimitProgress(
          contributionLimit,
          from,
          to,
          money(contributed),
          money((contributionLimit.limitAmount - contributed).max(0)),
          pct(contributed, contributionLimit.limitAmount)
        )
      }
  }

}
