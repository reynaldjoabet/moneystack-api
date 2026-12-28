package moneystack.model.budget

import java.time.{LocalDate, YearMonth}

import moneystack.model.money.{CurrencyCode, FxTable}
import moneystack.model.KeyedEnum
import moneystack.model.Period

/**
  * What the lines or the columns of a pivot table are.
  */
enum PivotDimension(val key: String) derives CanEqual {

  case Category extends PivotDimension("category")

  /**
    * With the subcategories in it.
    */
  case ParentCategory extends PivotDimension("parent_category")
  case Payee          extends PivotDimension("payee")

  /**
    * What has several tags is under each of them.
    */
  case Tag           extends PivotDimension("tag")
  case BudgetAccount extends PivotDimension("account")
  case Month         extends PivotDimension("month")

}

object PivotDimension extends KeyedEnum[PivotDimension] { def key(a: PivotDimension) = a.key }

/**
  * Entries of one line and one column, added up by the database as in [[EntrySum]]. A key is an id
  * or a month; there is none when the entry has no payee, for example.
  */
final case class PivotSum(
    lineKey: Option[String],
    columnKey: Option[String],
    currency: CurrencyCode,
    rateDay: Option[LocalDate],
    single: Option[Long],
    sumMinor: Long,
    count: Long
) {

  def convertedTo(
      targetCurrency: CurrencyCode,
      fxTable: FxTable
  ): Either[BudgetError, PivotAmount] =
    EntrySum
      .converted(fxTable, currency, targetCurrency, rateDay, single, sumMinor, count)
      .map(PivotAmount(lineKey, columnKey, _))

}

final case class PivotAmount(
    lineKey: Option[String],
    columnKey: Option[String],
    amountMinor: Long
)

final case class PivotColumn(key: Option[String], name: String, totalMinor: Long)

/**
  * `amountsMinor` has one amount for each column, in their order.
  */
final case class PivotLine(
    key: Option[String],
    name: String,
    totalMinor: Long,
    amountsMinor: List[Long]
)

final case class PivotTable(
    lineDimension: PivotDimension,
    columnDimension: PivotDimension,
    period: Period,
    currency: CurrencyCode,
    columns: List[PivotColumn],
    lines: List[PivotLine],
    totalMinor: Long
)

/**
  * The amounts of a table: those inside, and the totals at its sides. They are added up separately,
  * because what has two tags is in two lines but only once in the total.
  */
final case class PivotAmounts(
    inside: List[PivotAmount],
    ofLines: List[PivotAmount],
    ofColumns: List[PivotAmount],
    ofAll: List[PivotAmount]
)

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
    case _                    => totals.toList.sortBy((key, total) => (-total, name(key))).map(_._1)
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
    val lineName     = nameOf(lineDimension)
    val columnName   = nameOf(columnDimension)
    val lineTotals   = added(pivotAmounts.ofLines, _.lineKey)
    val columnTotals = added(pivotAmounts.ofColumns, _.columnKey)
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
          pivotAmounts.ofAll.map(_.amountMinor).foldLeft(0L)(Math.addExact)
        )
      },
      tooLarge
    )
  }

  val tooLarge: BudgetError =
    BudgetError.Invalid("the table would be too large, ask for a shorter period or other lines")

}
