package moneystack.model.portfolio

import java.time.LocalDate

import scala.annotation.tailrec

import moneystack.model.money.{CurrencyCode, FxTable}

/**
  * An open tax lot; `costBase` is the cost in base currency at the acquisition-date rate.
  */
final case class Lot(
    activityId: ActivityId,
    acquiredOn: LocalDate,
    quantity: BigDecimal,
    cost: BigDecimal,
    costBase: BigDecimal
)

/**
  * The open lots of one asset, oldest first, with their totals. The totals are kept up to date by
  * each change and not summed again: a daily history asks for them after every activity, and an
  * account can have tens of thousands of lots. Hence the private constructor.
  */
final case class Position private (
    assetId: AssetId,
    currency: CurrencyCode,
    lots: Vector[Lot],
    lastTradePrice: Option[BigDecimal],
    quantity: BigDecimal,
    cost: BigDecimal,
    costBase: BigDecimal,
    splits: Int
) {

  def averageCost: Option[BigDecimal] = Option.when(quantity > 0)(cost / quantity)

  def traded(price: BigDecimal): Position = copy(lastTradePrice = Some(price))

  def add(lot: Lot): Position =
    copy(
      lots = lots :+ lot,
      quantity = quantity + lot.quantity,
      cost = cost + lot.cost,
      costBase = costBase + lot.costBase
    )

  def split(ratio: BigDecimal): Position =
    Position
      .of(
        assetId,
        currency,
        lots.map(lot => lot.copy(quantity = lot.quantity * ratio)),
        lastTradePrice.map(_ / ratio)
      )
      .copy(splits = splits + 1)

  /**
    * Removes `wanted` from the oldest lots, and returns what is left and the slices taken. Looks
    * only at the lots it uses. The caller checks that there is enough.
    */
  def take(wanted: BigDecimal): (Position, Vector[Lot]) = {
    @tailrec
    def loop(
        restLots: Vector[Lot],
        taken: Vector[Lot],
        need: BigDecimal
    ): (Vector[Lot], Vector[Lot]) =
      restLots match {
        case lot +: laterLots if need > 0 =>
          if (lot.quantity <= need) loop(laterLots, taken :+ lot, need - lot.quantity)
          else {
            val share   = need / lot.quantity
            val usedLot =
              lot.copy(quantity = need, cost = lot.cost * share, costBase = lot.costBase * share)
            val keptLot = lot.copy(
              quantity = lot.quantity - need,
              cost = lot.cost - usedLot.cost,
              costBase = lot.costBase - usedLot.costBase
            )
            (keptLot +: laterLots, taken :+ usedLot)
          }
        case _ => (restLots, taken)
      }

    val (remainingLots, taken) = loop(lots, Vector.empty, wanted)
    val remaining              =
      // Nothing is left of the totals either, not even a rounding difference
      if (remainingLots.isEmpty)
        Position.empty(assetId, currency).copy(lastTradePrice = lastTradePrice)
      else
        copy(
          lots = remainingLots,
          quantity = quantity - taken.map(_.quantity).sum,
          cost = cost - taken.map(_.cost).sum,
          costBase = costBase - taken.map(_.costBase).sum
        )
    (remaining, taken)
  }

}

object Position {

  /**
    * Most splits of a position while it stays open. Each one changes every lot, so without a limit
    * thousands of splits of thousands of lots took 20 seconds of every report. Not a measured
    * limit: no real asset comes near it.
    */
  inline val MaxSplits = 100

  def empty(assetId: AssetId, currency: CurrencyCode): Position =
    of(assetId, currency, Vector.empty, None)

  def of(
      assetId: AssetId,
      currency: CurrencyCode,
      lots: Vector[Lot],
      lastTradePrice: Option[BigDecimal]
  ): Position =
    Position(
      assetId,
      currency,
      lots,
      lastTradePrice,
      lots.map(_.quantity).sum,
      lots.map(_.cost).sum,
      lots.map(_.costBase).sum,
      splits = 0
    )

}

/**
  * A FIFO disposal slice. Proceeds are net of the selling fee.
  */
final case class Disposal(
    activityId: ActivityId,
    accountId: InvestmentAccountId,
    assetId: AssetId,
    date: LocalDate,
    quantity: BigDecimal,
    proceeds: BigDecimal,
    cost: BigDecimal,
    currency: CurrencyCode,
    proceedsBase: BigDecimal,
    costBase: BigDecimal
) {

  def realized: BigDecimal     = proceeds - cost
  def realizedBase: BigDecimal = proceedsBase - costBase

}

final case class IncomeEvent(
    activityId: ActivityId,
    accountId: InvestmentAccountId,
    assetId: Option[AssetId],
    kind: ActivityType,
    date: LocalDate,
    currency: CurrencyCode,
    amount: BigDecimal,
    amountBase: BigDecimal
)

/**
  * Money crossing the account boundary, in base currency (positive in). `counterAccount` is set for
  * transfers, which only count as flows when the other side is outside the measured scope.
  */
final case class CashFlow(
    date: LocalDate,
    amountBase: BigDecimal,
    transfer: Boolean,
    counterAccount: Option[InvestmentAccountId]
)

/**
  * An account's state after replaying its activities.
  */
final case class Book(
    accountId: InvestmentAccountId,
    positions: Map[AssetId, Position],
    cash: Map[CurrencyCode, BigDecimal],
    disposals: Vector[Disposal],
    income: Vector[IncomeEvent],
    flows: Vector[CashFlow]
) {

  def openPositions: List[Position] = positions.values.filter(_.quantity > 0).toList

  /**
    * External contributions to date: deposits less withdrawals, plus external transfers.
    */
  def netContribution: BigDecimal =
    flows.filterNot(f => f.transfer && f.counterAccount.isDefined).map(_.amountBase).sum

}

object Book {

  def empty(investmentAccountId: InvestmentAccountId): Book =
    Book(investmentAccountId, Map.empty, Map.empty, Vector.empty, Vector.empty, Vector.empty)

}

/**
  * Replays activities into positions, cash, realised gains, income and flows.
  */
object ActivityReplay {

  final case class ReplayContext(
      assets: Map[AssetId, Asset],
      prices: PriceTable,
      fx: FxTable,
      base: CurrencyCode
  )

  /**
    * Activities in the order they are applied: by date, then as entered.
    */
  def ordered(activities: List[Activity]): List[Activity] =
    activities.sortBy(a => (a.date, a.createdAt, a.id.value))

  /**
    * Asset transfers are marked at the price on their own date, so replaying them needs quote
    * history.
    */
  def needsQuoteHistory(activity: Activity): Boolean =
    (activity.kind == ActivityType.TransferIn || activity.kind == ActivityType.TransferOut) && activity.assetId.isDefined

  def replay(
      investmentAccountId: InvestmentAccountId,
      activities: List[Activity],
      replayContext: ReplayContext
  ): Either[PortfolioError, Book] =
    ordered(activities).foldLeft[Either[PortfolioError, Book]](
      Right(Book.empty(investmentAccountId))
    )((acc, a) => acc.flatMap(applyActivity(_, a, replayContext)))

  /**
    * Checks an activity's shape before it is applied.
    */
  def validate(activity: Activity, assets: Map[AssetId, Asset]): Either[PortfolioError, Unit] = {
    def need(ok: Boolean, message: => String) =
      Either.cond(ok, (), PortfolioError.InvalidActivity(s"${activity.kind.key}: $message"))
    val quantity = activity.quantity.getOrElse(BigDecimal(0))
    val amount   = activity.amount.getOrElse(BigDecimal(0))
    for {
      asset <- activity.assetId.traverseAsset(assets)
      _     <- need(!activity.kind.needsAsset || asset.isDefined, "an asset is required")
      _     <- asset.fold(Right(()))(knownAsset =>
             Either.cond(
               knownAsset.currency == activity.currency,
               (),
               PortfolioError.CurrencyMismatch(knownAsset.currency, activity.currency)
             )
           )
      _ <- need(activity.fee >= 0, "fee must not be negative")
      _ <- activity.kind match {
             case ActivityType.Buy | ActivityType.Sell =>
               need(
                 quantity > 0 && activity.unitPrice.exists(_ >= 0),
                 "needs a positive quantity and a unit price"
               )
             case ActivityType.TransferIn | ActivityType.TransferOut =>
               if (asset.isDefined)
                 need(
                   quantity > 0 && activity.unitPrice.exists(_ >= 0),
                   "an asset transfer needs a positive quantity and a unit cost"
                 )
               else need(amount > 0, "a cash transfer needs a positive amount")
             case ActivityType.Split      => need(amount > 0, "needs a positive split ratio in amount")
             case ActivityType.Adjustment => need(quantity != 0, "needs a non-zero quantity change")
             case ActivityType.Fee        => need(amount > 0 || activity.fee > 0, "needs an amount")
             case _                       => need(amount > 0, "needs a positive amount")
           }
    } yield ()
  }

  def applyActivity(
      book: Book,
      activity: Activity,
      replayContext: ReplayContext
  ): Either[PortfolioError, Book] =
    validate(activity, replayContext.assets).flatMap { _ =>
      val quantity              = activity.quantity.getOrElse(BigDecimal(0))
      val price                 = activity.unitPrice.getOrElse(BigDecimal(0))
      val amount                = activity.amount.getOrElse(BigDecimal(0))
      def toBase(x: BigDecimal) =
        replayContext.fx.convert(x, activity.currency, replayContext.base, activity.date)
      def cash(delta: BigDecimal) =
        book.cash.updated(
          activity.currency,
          book.cash.getOrElse(activity.currency, BigDecimal(0)) + delta
        )
      def flow(x: BigDecimal, transfer: Boolean) =
        toBase(x).map(b =>
          book.flows :+ CashFlow(
            activity.date,
            b,
            transfer,
            if (transfer && !activity.external) activity.counterAccountId else None
          )
        )

      activity.kind match {
        case ActivityType.Buy =>
          val cost = quantity * price + activity.fee
          for {
            costBase <- toBase(cost)
            position  = positionOf(book, activity)
          } yield book.copy(
            positions = book.positions.updated(
              position.assetId,
              position.add(Lot(activity.id, activity.date, quantity, cost, costBase)).traded(price)
            ),
            cash = cash(-cost)
          )

        case ActivityType.Sell =>
          val proceeds = quantity * price - activity.fee
          for {
            taken           <- take(book, activity, quantity, replayContext)
            (position, lots) = taken
            proceedsBase    <- toBase(proceeds)
            disposals        = allocateProceeds(book.accountId, activity, lots, proceeds, proceedsBase)
          } yield book.copy(
            positions = book.positions.updated(position.assetId, position.traded(price)),
            cash = cash(proceeds),
            disposals = book.disposals ++ disposals
          )

        case ActivityType.Dividend | ActivityType.Interest =>
          toBase(amount).map(b =>
            book.copy(
              cash = cash(amount - activity.fee),
              income = book.income :+ IncomeEvent(
                activity.id,
                book.accountId,
                activity.assetId,
                activity.kind,
                activity.date,
                activity.currency,
                amount,
                b
              )
            )
          )

        case ActivityType.Deposit =>
          flow(amount, transfer = false).map(flows =>
            book.copy(cash = cash(amount - activity.fee), flows = flows)
          )
        case ActivityType.Withdrawal =>
          flow(-amount, transfer = false).map(flows =>
            book.copy(cash = cash(-amount - activity.fee), flows = flows)
          )

        case ActivityType.TransferIn if activity.assetId.isDefined =>
          val cost   = quantity * price
          val marked =
            replayContext.prices
              .close(activity.assetId.get, activity.date)
              .getOrElse(price) * quantity
          for {
            costBase <- toBase(cost)
            flows    <- flow(marked, transfer = true)
            position  = positionOf(book, activity)
          } yield book.copy(
            positions = book.positions.updated(
              position.assetId,
              position.add(Lot(activity.id, activity.date, quantity, cost, costBase))
            ),
            cash = cash(-activity.fee),
            flows = flows
          )

        case ActivityType.TransferOut if activity.assetId.isDefined =>
          val marked =
            replayContext.prices
              .close(activity.assetId.get, activity.date)
              .getOrElse(price) * quantity
          for {
            taken        <- take(book, activity, quantity, replayContext)
            (position, _) = taken
            flows        <- flow(-marked, transfer = true)
          } yield book.copy(
            positions = book.positions.updated(position.assetId, position),
            cash = cash(-activity.fee),
            flows = flows
          )

        case ActivityType.TransferIn =>
          flow(amount, transfer = true).map(flows =>
            book.copy(cash = cash(amount - activity.fee), flows = flows)
          )
        case ActivityType.TransferOut =>
          flow(-amount, transfer = true).map(flows =>
            book.copy(cash = cash(-amount - activity.fee), flows = flows)
          )

        case ActivityType.Credit =>
          if (activity.external)
            flow(amount, transfer = false)
              .map(flows => book.copy(cash = cash(amount), flows = flows))
          else Right(book.copy(cash = cash(amount)))

        case ActivityType.Fee =>
          Right(book.copy(cash = cash(-(if (amount > 0) amount else activity.fee))))
        case ActivityType.Tax => Right(book.copy(cash = cash(-amount - activity.fee)))

        case ActivityType.Split =>
          val position = positionOf(book, activity)
          Either.cond(
            position.splits < Position.MaxSplits,
            book.copy(positions = book.positions.updated(position.assetId, position.split(amount))),
            PortfolioError.InvalidActivity(
              s"${activity.kind.key}: at most ${Position.MaxSplits} splits of an open position"
            )
          )

        case ActivityType.Adjustment =>
          if (quantity > 0) {
            val cost = quantity * price
            toBase(cost).map { costBase =>
              val position = positionOf(book, activity)
              book.copy(
                positions = book.positions.updated(
                  position.assetId,
                  position.add(Lot(activity.id, activity.date, quantity, cost, costBase))
                ),
                cash = cash(-activity.fee)
              )
            }
          } else
            take(book, activity, -quantity, replayContext).map { case (position, lots) =>
              book.copy(
                positions = book.positions.updated(position.assetId, position),
                cash = cash(-activity.fee),
                disposals = book.disposals ++ allocateProceeds(
                  book.accountId,
                  activity,
                  lots,
                  BigDecimal(0),
                  BigDecimal(0)
                )
              )
            }
      }
    }

  private def positionOf(book: Book, activity: Activity): Position = {
    val assetId = activity.assetId.get
    book.positions.getOrElse(assetId, Position.empty(assetId, activity.currency))
  }

  /**
    * Removes `quantity` FIFO; returns the remaining position and the lot slices taken.
    */
  private def take(
      book: Book,
      activity: Activity,
      quantity: BigDecimal,
      replayContext: ReplayContext
  ): Either[PortfolioError, (Position, Vector[Lot])] = {
    val position = positionOf(book, activity)
    if (position.quantity < quantity)
      Left(
        PortfolioError
          .InsufficientQuantity(
            replayContext.assets(position.assetId).symbol,
            position.quantity,
            quantity,
            activity.date
          )
      )
    else Right(position.take(quantity))
  }

  /**
    * Splits the proceeds across the lot slices by quantity; the last slice takes the remainder so
    * they sum exactly.
    */
  private def allocateProceeds(
      investmentAccountId: InvestmentAccountId,
      activity: Activity,
      lots: Vector[Lot],
      proceeds: BigDecimal,
      proceedsBase: BigDecimal
  ): Vector[Disposal] = {
    val total                                         = lots.map(_.quantity).sum
    def split(amount: BigDecimal): Vector[BigDecimal] =
      if (lots.isEmpty || total == 0) lots.map(_ => BigDecimal(0))
      else {
        val init = lots.init.map(l => amount * l.quantity / total)
        init :+ (amount - init.sum)
      }
    lots.zip(split(proceeds)).zip(split(proceedsBase)).map { case ((l, p), pb) =>
      Disposal(
        activity.id,
        investmentAccountId,
        activity.assetId.get,
        activity.date,
        l.quantity,
        p,
        l.cost,
        activity.currency,
        pb,
        l.costBase
      )
    }
  }

  extension (assetId: Option[AssetId]) {

    private def traverseAsset(assets: Map[AssetId, Asset]): Either[PortfolioError, Option[Asset]] =
      assetId match {
        case None    => Right(None)
        case Some(x) => assets.get(x).map(Some(_)).toRight(PortfolioError.AssetNotFound(x))
      }

  }

}
