package moneystack.model.portfolio

import java.time.LocalDate

import scala.collection.immutable.{SortedSet, TreeMap}

import moneystack.model.error.PortfolioError
import moneystack.model.money.CurrencyCode

object Valuation {

  private type PositionTotals = (marketValue: BigDecimal, costBasis: BigDecimal)
  private type SnapshotTotals = (balance: BigDecimal, netFlow: BigDecimal)

  private val zeroPositionTotals: PositionTotals =
    (marketValue = BigDecimal(0), costBasis = BigDecimal(0))

  private val zeroSnapshotTotals: SnapshotTotals =
    (balance = BigDecimal(0), netFlow = BigDecimal(0))

  private def round2(x: BigDecimal) = x.setScale(2, BigDecimal.RoundingMode.HALF_EVEN)

  /**
    * Market price of a position on `date`, and whether it came from a quote.
    */
  def priceOf(
      position: Position,
      replayContext: ReplayContext,
      date: LocalDate
  ): (price: BigDecimal, priced: Boolean) =
    replayContext.prices.close(position.assetId, date) match {
      case Some(closingPrice) => (price = closingPrice, priced = true)
      case None               =>
        (
          price = position.lastTradePrice.orElse(position.averageCost).getOrElse(BigDecimal(0)),
          priced = false
        )
    }

  /**
    * Daily values from `from` to `to`. History before `from` is replayed for books and flows, but
    * not valued.
    */
  def dailyValues(
      valuationScope: ValuationScope,
      replayContext: ReplayContext,
      from: LocalDate,
      to: LocalDate
  ): Either[PortfolioError, List[DailyValue]] =
    dailyValuesOn(
      valuationScope,
      replayContext,
      SortedSet.from(Iterator.iterate(from)(_.plusDays(1)).takeWhile(!_.isAfter(to)))
    )

  /**
    * The values on `dates` only. Between them, just the days on which something happened are
    * replayed. A date's `flow` is still that of its own day.
    */
  def dailyValuesOn(
      valuationScope: ValuationScope,
      replayContext: ReplayContext,
      dates: SortedSet[LocalDate]
  ): Either[PortfolioError, List[DailyValue]] = {
    val activityAccounts           = valuationScope.accounts.filter(_.tracking == Tracking.Activities)
    val balanceAccounts            = valuationScope.accounts.filter(_.tracking == Tracking.Balances)
    val activitiesByAccountAndDate = activityAccounts
      .map(account =>
        account.id -> ActivityReplay
          .ordered(valuationScope.activities.getOrElse(account.id, Nil))
          .groupBy(_.date)
      )
      .toMap
    val snapshotsByAccount = snapshotsByDate(balanceAccounts, valuationScope)
    val eventDates         = (activitiesByAccountAndDate.values.flatMap(_.keys) ++ snapshotsByAccount.values
      .flatMap(_.keys))
      .filter(day => dates.lastOption.exists(!day.isAfter(_)))

    if (eventDates.isEmpty) Right(Nil)
    else {
      val replayDates = (dates ++ eventDates).toList

      type ReplayState =
        (Map[InvestmentAccountId, Book], OpenHoldings, BigDecimal, List[DailyValue])
      val initialState: ReplayState = (
        activityAccounts.map(account => account.id -> Book.empty(account.id)).toMap,
        OpenHoldings.empty,
        BigDecimal(0),
        Nil
      )

      replayDates
        .foldLeft[Either[PortfolioError, ReplayState]](Right(initialState)) { (acc, day) =>
          acc.flatMap { case (previousBooks, previousHoldings, netContribution, dailyValues) =>
            for {
              updatedBooks <-
                activityAccounts.foldLeft[Either[PortfolioError, Map[InvestmentAccountId, Book]]](
                  Right(previousBooks)
                ) { (booksSoFar, investmentAccount) =>
                  booksSoFar.flatMap { booksByAccount =>
                    activitiesByAccountAndDate(investmentAccount.id)
                      .get(day)
                      .fold(Right(booksByAccount))(
                        _.foldLeft[Either[PortfolioError, Book]](
                          Right(booksByAccount(investmentAccount.id))
                        )((bookResult, activity) =>
                          bookResult.flatMap(
                            ActivityReplay.applyActivity(_, activity, replayContext)
                          )
                        ).map(booksByAccount.updated(investmentAccount.id, _))
                      )
                  }
                }
              currentBooks = updatedBooks.values.toList
              tradedAssets =
                activityAccounts
                  .flatMap(account => activitiesByAccountAndDate(account.id).getOrElse(day, Nil))
                  .flatMap(_.assetId)
                  .distinct
              openHoldings = previousHoldings.updated(tradedAssets, currentBooks)
              isReportDate = dates(day)
              // Only a book that changed today has new flows.
              changedBooks         = currentBooks.filter(book => book ne previousBooks(book.accountId))
              externalActivityFlow =
                changedBooks
                  .flatMap(book => book.flows.drop(previousBooks(book.accountId).flows.size))
                  .filter(valuationScope.isExternal)
                  .map(_.amountBase)
                  .sum
              positions <- if (isReportDate) positionTotals(openHoldings, replayContext, day)
                           else Right(zeroPositionTotals)
              cash <-
                if (isReportDate) cashValue(currentBooks, replayContext, day)
                else Right(BigDecimal(0))
              // Snapshots between report dates still affect net contributions.
              snapshots <-
                if (isReportDate || snapshotsByAccount.values.exists(_.contains(day)))
                  snapshotTotals(balanceAccounts, snapshotsByAccount, replayContext, day)
                else Right(zeroSnapshotTotals)
              dailyNetFlow       = externalActivityFlow + snapshots.netFlow
              updatedDailyValues =
                if (isReportDate)
                  DailyValue(
                    day,
                    round2(positions.marketValue + snapshots.balance),
                    round2(cash),
                    round2(positions.marketValue + cash + snapshots.balance),
                    round2(positions.costBasis),
                    round2(netContribution + dailyNetFlow),
                    round2(dailyNetFlow)
                  ) :: dailyValues
                else dailyValues
            } yield (updatedBooks, openHoldings, netContribution + dailyNetFlow, updatedDailyValues)
          }
        }
        .map((_, _, _, values) => values.reverse)
    }
  }

  /**
    * The total of [[dailyValues]] on `date`, from `books` that are replayed until then.
    */
  def totalOn(
      valuationScope: ValuationScope,
      books: List[Book],
      replayContext: ReplayContext,
      date: LocalDate
  ): Either[PortfolioError, BigDecimal] = {
    val balanceAccounts = valuationScope.accounts.filter(_.tracking == Tracking.Balances)
    for {
      positions <- positionTotals(OpenHoldings.of(books), replayContext, date)
      cash      <- cashValue(books, replayContext, date)
      snapshots <- snapshotTotals(
                     balanceAccounts,
                     snapshotsByDate(balanceAccounts, valuationScope),
                     replayContext,
                     date
                   )
    } yield round2(positions.marketValue + cash + snapshots.balance)
  }

  private def snapshotsByDate(
      balanceAccounts: List[InvestmentAccount],
      valuationScope: ValuationScope
  ): Map[InvestmentAccountId, TreeMap[LocalDate, BalanceSnapshot]] =
    balanceAccounts
      .map(account =>
        account.id -> TreeMap.from(
          valuationScope.snapshots
            .getOrElse(account.id, Nil)
            .map(snapshot => snapshot.date -> snapshot)
        )
      )
      .toMap

  private def positionTotals(
      openHoldings: OpenHoldings,
      replayContext: ReplayContext,
      day: LocalDate
  ): Either[PortfolioError, PositionTotals] =
    sumInBase(openHoldings.marketValues(replayContext, day), replayContext, day).map(marketValue =>
      (marketValue = marketValue, costBasis = openHoldings.costBase)
    )

  /**
    * Adds up what is in the same currency before converting it. A rate through the euro has 34
    * digits, so that converting each position by itself took most of the time of a long report.
    */
  private def sumInBase(
      amounts: List[(CurrencyCode, BigDecimal)],
      replayContext: ReplayContext,
      day: LocalDate
  ): Either[PortfolioError, BigDecimal] =
    amounts
      .groupMapReduce((currency, _) => currency)((_, amount) => amount)(_ + _)
      .foldLeft[Either[PortfolioError, BigDecimal]](Right(BigDecimal(0))) {
        case (acc, (currency, amount)) =>
          acc.flatMap(sum =>
            replayContext.fx.convert(amount, currency, replayContext.base, day).map(sum + _)
          )
      }

  private def cashValue(
      books: List[Book],
      replayContext: ReplayContext,
      day: LocalDate
  ): Either[PortfolioError, BigDecimal] =
    sumInBase(books.flatMap(_.cash), replayContext, day)

  /**
    * Latest snapshot value of balance accounts, and the change in invested amount on snapshot days.
    */
  private def snapshotTotals(
      investmentAccounts: List[InvestmentAccount],
      snapshotsByAccount: Map[InvestmentAccountId, TreeMap[LocalDate, BalanceSnapshot]],
      replayContext: ReplayContext,
      day: LocalDate
  ): Either[PortfolioError, SnapshotTotals] =
    investmentAccounts.foldLeft[Either[PortfolioError, SnapshotTotals]](
      Right(zeroSnapshotTotals)
    ) { (acc, account) =>
      val snapshots        = snapshotsByAccount(account.id)
      val currentSnapshot  = snapshots.get(day)
      val previousSnapshot = snapshots.maxBefore(day).map((_, snapshot) => snapshot)
      val balance          = currentSnapshot.orElse(previousSnapshot).fold(BigDecimal(0))(_.balance)
      val investedChange   = currentSnapshot.fold(BigDecimal(0)) { snapshot =>
        snapshot.invested - previousSnapshot.fold(BigDecimal(0))(_.invested)
      }
      for {
        totals      <- acc
        balanceBase <-
          replayContext.fx.convert(
            balance,
            account.currency,
            replayContext.base,
            day
          )
        netFlowBase <-
          replayContext.fx.convert(investedChange, account.currency, replayContext.base, day)
      } yield (balance = totals.balance + balanceBase, netFlow = totals.netFlow + netFlowBase)
    }

  /**
    * Open positions across `books`, merged per asset and valued on `asOf`.
    */
  def holdings(
      books: List[Book],
      replayContext: ReplayContext,
      asOf: LocalDate
  ): Either[PortfolioError, List[HoldingView]] = {
    val positionsByAsset = books
      .flatMap(book =>
        book.openPositions.map(position => (accountId = book.accountId, position = position))
      )
      .groupBy(_.position.assetId)
    positionsByAsset.toList
      .foldLeft[Either[PortfolioError, List[HoldingView]]](Right(Nil)) {
        case (acc, (assetId, accountPositions)) =>
          val asset          = replayContext.assets(assetId)
          val mergedPosition = Position.of(
            assetId,
            asset.currency,
            accountPositions.flatMap(_.position.lots).toVector,
            accountPositions.flatMap(_.position.lastTradePrice).lastOption
          )
          val (price, hasQuote) = priceOf(mergedPosition, replayContext, asOf)
          val marketValue       = mergedPosition.quantity * price
          for {
            holdingViews    <- acc
            marketValueBase <-
              replayContext.fx.convert(marketValue, asset.currency, replayContext.base, asOf)
          } yield HoldingView(
            assetId,
            asset.symbol,
            asset.name,
            asset.kind,
            asset.currency,
            mergedPosition.quantity,
            mergedPosition.averageCost.getOrElse(BigDecimal(0)),
            price,
            hasQuote,
            round2(marketValue),
            round2(marketValueBase),
            round2(mergedPosition.costBase),
            round2(marketValueBase - mergedPosition.costBase),
            Option.when(mergedPosition.costBase.signum != 0)(
              ((marketValueBase - mergedPosition.costBase) / mergedPosition.costBase * 100)
                .setScale(
                  4,
                  BigDecimal.RoundingMode.HALF_EVEN
                )
            ),
            BigDecimal(0),
            accountPositions.map(_.accountId).distinct
          ) :: holdingViews
      }
      .map { holdings =>
        val totalMarketValueBase = holdings.map(_.marketValueBase).sum
        holdings
          .map(holding =>
            holding.copy(weightPct =
              if (totalMarketValueBase.signum == 0) BigDecimal(0)
              else
                (holding.marketValueBase / totalMarketValueBase * 100)
                  .setScale(4, BigDecimal.RoundingMode.HALF_EVEN)
            )
          )
          .sortBy(-_.marketValueBase)
      }
  }

}
