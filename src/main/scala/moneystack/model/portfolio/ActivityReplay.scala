package moneystack.model.portfolio

import moneystack.model.error.PortfolioError
import moneystack.model.money.{CurrencyCode, FxTable}

/**
  * Replays activities into positions, cash, realised gains, income and flows.
  */
object ActivityReplay {

  /**
    * Activities in the order they are applied: by date, then as entered.
    */
  def ordered(activities: List[Activity]): List[Activity] =
    activities.sortBy(a => (a.date, a.createdAt, a.id.value))

  /**
    * Asset transfers are marked at the price on their own date.
    */
  def needsQuote(activity: Activity): Boolean =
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

  /**
    * What a dividend or interest brings in, which needs nothing of the activities before it.
    */
  def incomeOf(
      activity: Activity,
      fxTable: FxTable,
      base: CurrencyCode
  ): Either[PortfolioError, IncomeEvent] = {
    val amount = activity.amount.getOrElse(BigDecimal(0))
    fxTable
      .convert(amount, activity.currency, base, activity.date)
      .map(amountBase =>
        IncomeEvent(
          activity.id,
          activity.accountId,
          activity.assetId,
          activity.kind,
          activity.date,
          activity.currency,
          amount,
          amountBase
        )
      )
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
          incomeOf(activity, replayContext.fx, replayContext.base).map(incomeEvent =>
            book.copy(cash = cash(amount - activity.fee), income = book.income :+ incomeEvent)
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
      if (lots.isEmpty || total.signum == 0) lots.map(_ => BigDecimal(0))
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
