package moneystack.model.portfolio

import java.time.{LocalDate, YearMonth}

import scala.math.BigDecimal.RoundingMode

import moneystack.model.error.PortfolioError
import moneystack.model.money.{CurrencyCode, FxTable}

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
    val byAsset         = classifications.filter(_.taxonomy.value == taxonomy).groupBy(_.assetId)
    val allocationParts = holdings.flatMap { holding =>
      taxonomy match {
        case AssetKindTaxonomy => List(holding.kind.key -> holding.marketValueBase)
        case CurrencyTaxonomy  => List((holding.currency: String) -> holding.marketValueBase)
        case _                 =>
          val ownClassifications = byAsset.getOrElse(holding.assetId, Nil)
          val shares             = ownClassifications.map(classification =>
            classification.category -> holding.marketValueBase * classification.weightBps.value / 10_000
          )
          val unclassifiedValue =
            holding.marketValueBase - shares.map((_, marketValue) => marketValue).sum
          if (unclassifiedValue > 0) shares :+ (Unclassified -> unclassifiedValue) else shares
      }
    } ++ Option.when(cash.signum != 0)(CashCategory -> cash)
    val totalMarketValue = allocationParts.map((_, marketValue) => marketValue).sum
    allocationParts
      .groupMapReduce((category, _) => category)((_, marketValue) => marketValue)(_ + _)
      .toList
      .map { case (category, marketValue) =>
        Slice(category, money(marketValue), pct(marketValue, totalMarketValue))
      }
      .sortBy(s => -s.value)
  }

  def validateTargets(targets: List[(String, Int)]): Either[PortfolioError, Unit] =
    if (targets.isEmpty) Right(())
    else if (targets.map((category, _) => category).distinct.size != targets.size)
      Left(PortfolioError.InvalidTargets("each category may appear once"))
    else if (targets.map((_, weightBps) => weightBps).sum != 10_000)
      Left(
        PortfolioError.InvalidTargets(
          s"weights must sum to 10000 bps, got ${targets.map((_, weightBps) => weightBps).sum}"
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
    val currentByCategory: Map[String, BigDecimal] = slices.map(s => s.category -> s.value).toMap
    val totalAfterDeposit                          = currentByCategory.values.sum + newCash
    val targetByCategory                           =
      targets.map(t => (t.category: String) -> totalAfterDeposit * t.weightBps.value / 10_000).toMap
    val categories = (currentByCategory.keySet ++ targetByCategory.keySet).toList.sorted
    rebalanceMode match {
      case RebalanceMode.Full =>
        categories.map(category =>
          RebalanceTrade(
            category,
            money(currentByCategory.getOrElse(category, BigDecimal(0))),
            money(targetByCategory.getOrElse(category, BigDecimal(0))),
            money(
              targetByCategory.getOrElse(category, BigDecimal(0)) - currentByCategory.getOrElse(
                category,
                BigDecimal(0)
              )
            )
          )
        )
      case RebalanceMode.BuyOnly =>
        val shortfallByCategory = categories
          .map(category =>
            category -> (targetByCategory.getOrElse(category, BigDecimal(0)) - currentByCategory
              .getOrElse(category, BigDecimal(0))).max(0)
          )
          .toMap
        val totalShortfall = shortfallByCategory.values.sum
        categories.map { category =>
          val trade =
            if (totalShortfall.signum == 0) BigDecimal(0)
            else newCash * shortfallByCategory(category) / totalShortfall
          RebalanceTrade(
            category,
            money(currentByCategory.getOrElse(category, BigDecimal(0))),
            money(targetByCategory.getOrElse(category, BigDecimal(0))),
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
      byMonth =
        periodEvents.groupBy(e => YearMonth.from(e.date)).toList.sortBy((month, _) => month).map {
          case (m, incomeEvents) =>
            m -> sum(incomeEvents)
        },
      byAsset = periodEvents
        .flatMap(e => e.assetId.map(_ -> e))
        .groupBy((assetId, _) => assetId)
        .toList
        .map { case (assetId, events) => assetId -> sum(events.map((_, event) => event)) }
        .sortBy((_, income) => -income),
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
    val limitStart =
      contributionLimit.startDate.getOrElse(LocalDate.of(contributionLimit.year, 1, 1))
    val limitEnd  = contributionLimit.endDate.getOrElse(LocalDate.of(contributionLimit.year, 12, 31))
    val cashFlows = books
      .filter(b => contributionLimit.accountIds.contains(b.accountId))
      .flatMap(
        _.flows.filter(cashFlow =>
          !(cashFlow.transfer && cashFlow.counterAccount.isDefined) && cashFlow.amountBase > 0 && !cashFlow.date
            .isBefore(limitStart) && !cashFlow.date.isAfter(limitEnd)
        )
      )
    cashFlows
      .foldLeft[Either[PortfolioError, BigDecimal]](Right(BigDecimal(0))) { (acc, cashFlow) =>
        acc.flatMap(contributedSoFar =>
          fxTable
            .convert(cashFlow.amountBase, base, contributionLimit.currency, cashFlow.date)
            .map(contributedSoFar + _)
        )
      }
      .map { contributed =>
        LimitProgress(
          contributionLimit,
          limitStart,
          limitEnd,
          money(contributed),
          money((contributionLimit.limitAmount - contributed).max(0)),
          pct(contributed, contributionLimit.limitAmount)
        )
      }
  }

}
