package moneystack.model.budget

import java.time.YearMonth

import moneystack.model.error.BudgetError
import moneystack.model.money.CurrencyCode
import moneystack.model.Period

object Pivots {

  /**
    * Most amounts in a table, the empty ones included.
    */
  val MaxCells = 50_000

  private def withoutKey(pivotDimension: PivotDimension): String = pivotDimension match {
    case PivotDimension.Category | PivotDimension.ParentCategory => "Uncategorized"
    case PivotDimension.Payee                                    => "No payee"
    case PivotDimension.Tag                                      => "Untagged"
    case PivotDimension.BudgetAccount | PivotDimension.Month     => ""
  }

  private def monthsOf(period: Period): List[Option[String]] =
    Iterator
      .iterate(YearMonth.from(period.from))(_.plusMonths(1))
      .takeWhile(!_.isAfter(YearMonth.from(period.to)))
      .map(month => Some(month.toString))
      .toList

  /**
    * The largest first; months in their order, and also those with nothing in them.
    */
  private def ordered(
      pivotDimension: PivotDimension,
      period: Period,
      totals: Map[Option[String], Long],
      name: Option[String] => String
  ): List[Option[String]] = pivotDimension match {
    case PivotDimension.Month => monthsOf(period)
    case _                    => totals.toList.sortBy((key, total) => (-total, name(key))).map((key, _) => key)
  }

  private def added(
      amounts: List[PivotAmount],
      key: PivotAmount => Option[String]
  ): Map[Option[String], Long] = amounts.groupMapReduce(key)(_.amountMinor)(Math.addExact)

  /**
    * `names` has the names of the ids; what a user can't see the name of keeps an empty one.
    */
  def table(
      lineDimension: PivotDimension,
      columnDimension: PivotDimension,
      period: Period,
      currency: CurrencyCode,
      pivotAmounts: PivotAmounts,
      names: Map[String, String]
  ): Either[BudgetError, PivotTable] = {
    def nameOf(pivotDimension: PivotDimension)(key: Option[String]): String = key match {
      case None                                                  => withoutKey(pivotDimension)
      case Some(month) if pivotDimension == PivotDimension.Month => month
      case Some(id)                                              => names.getOrElse(id, "")
    }
    val lineName   = nameOf(lineDimension)
    val columnName = nameOf(columnDimension)
    // A total of one tag has all that is inside; one over all tags counts each entry once
    def amountsFor(pivotDimension: PivotDimension) =
      if (pivotDimension == PivotDimension.Tag) pivotAmounts.inside else pivotAmounts.countedOnce
    val lineTotals   = added(amountsFor(lineDimension), _.lineKey)
    val columnTotals = added(amountsFor(columnDimension), _.columnKey)
    val lineKeys     = ordered(lineDimension, period, lineTotals, lineName)
    val columnKeys   = ordered(columnDimension, period, columnTotals, columnName)
    Either.cond(
      lineKeys.size.toLong * columnKeys.size <= MaxCells, {
        val inside = pivotAmounts.inside
          .groupMapReduce(amount => (amount.lineKey, amount.columnKey))(_.amountMinor)(
            Math.addExact
          )
        PivotTable(
          lineDimension,
          columnDimension,
          period,
          currency,
          columnKeys.map(key => PivotColumn(key, columnName(key), columnTotals.getOrElse(key, 0L))),
          lineKeys.map(key =>
            PivotLine(
              key,
              lineName(key),
              lineTotals.getOrElse(key, 0L),
              columnKeys.map(columnKey => inside.getOrElse((key, columnKey), 0L))
            )
          ),
          pivotAmounts.countedOnce.map(_.amountMinor).foldLeft(0L)(Math.addExact)
        )
      },
      tooLarge
    )
  }

  val tooLarge: BudgetError =
    BudgetError.Invalid("the table would be too large, ask for a shorter period or other lines")

}
