package moneystack.model.portfolio

import java.time.temporal.ChronoUnit
import java.time.LocalDate

import scala.annotation.tailrec
import scala.math.BigDecimal.RoundingMode

import moneystack.model.money.CurrencyCode

object Performance {

  val DaysPerYear: Double        = 365.25
  val MinAnnualizationDays: Long = 30L

  /**
    * Daily returns aren't measured off a base below one unit of currency.
    */
  private val MinBase = BigDecimal(1)

  private def scale(x: BigDecimal) = x.setScale(6, RoundingMode.HALF_EVEN)

  private def dailyReturn(previous: DailyValue, current: DailyValue): BigDecimal =
    if (previous.total < MinBase) BigDecimal(0)
    else (current.total - current.flow - previous.total) / previous.total

  def dailyReturns(series: List[DailyValue]): List[(LocalDate, BigDecimal)] =
    series
      .lazyZip(series.drop(1))
      .map((previous, current) => current.date -> dailyReturn(previous, current))

  def measure(series: List[DailyValue]): Option[Returns] = new Growth(series).measure

  def curve(series: List[DailyValue]): List[ReturnPoint] = new Growth(series).curve

  def report(base: CurrencyCode, series: List[DailyValue]): PerformanceReport = {
    val growth = new Growth(series)
    PerformanceReport(base, growth.measure, growth.curve)
  }

  // Both the chart and the summary use the same unrounded growth index.
  private final class Growth(series: List[DailyValue]) {

    private val daily = series.lazyZip(series.drop(1)).map(dailyReturn)
    private val index = daily.scanLeft(BigDecimal(1))((acc, r) => acc * (1 + r))

    def curve: List[ReturnPoint] =
      series.headOption.toList.map(h => ReturnPoint(h.date, h.total, BigDecimal(0))) ++
        series
          .drop(1)
          .lazyZip(index.tail)
          .map((dv, growth) => ReturnPoint(dv.date, dv.total, scale(growth - 1)))

    def measure: Option[Returns] =
      for {
        firstDailyValue <- series.headOption
        lastDailyValue  <- series.lastOption
      } yield {
        val twr   = index.last - 1
        val days  = ChronoUnit.DAYS.between(firstDailyValue.date, lastDailyValue.date)
        val flows = series.drop(1).map(_.flow).sum
        Returns(
          from = firstDailyValue.date,
          to = lastDailyValue.date,
          startValue = firstDailyValue.total,
          endValue = lastDailyValue.total,
          netFlows = flows,
          gain = lastDailyValue.total - firstDailyValue.total - flows,
          twr = scale(twr),
          twrAnnualized = annualize(twr, days).map(scale),
          mwr = xirr(cashFlows(series)).map(scale),
          volatility = volatility(daily).map(scale),
          maxDrawdown = scale(maxDrawdown(index))
        )
      }

  }

  /**
    * None when a `Double` cannot hold it: a price that jumps far in a short time gives a yearly
    * figure without end, and `BigDecimal` throws for one.
    */
  private def finite(x: Double): Option[BigDecimal] = Option.when(x.isFinite)(BigDecimal(x))

  /**
    * None for a period that is too short, and for a return that is too large to tell.
    */
  def annualize(total: BigDecimal, days: Long): Option[BigDecimal] =
    Option
      .when(days >= MinAnnualizationDays && total > -1)(
        math.pow((1 + total).toDouble, DaysPerYear / days.toDouble) - 1
      )
      .flatMap(finite)

  /**
    * The investor's view: paying in is negative, the closing value is a final inflow.
    */
  def cashFlows(series: List[DailyValue]): List[(LocalDate, BigDecimal)] =
    series match {
      case Nil                                => Nil
      case firstDailyValue :: restDailyValues =>
        val opening =
          if (firstDailyValue.total.signum != 0)
            List(firstDailyValue.date -> -firstDailyValue.total)
          else Nil
        opening ++ restDailyValues.filter(_.flow.signum != 0).map(d => d.date -> -d.flow) ++ List(
          series.last.date -> series.last.total
        )
    }

  /**
    * Annual internal rate of return: Newton's method, falling back to bisection.
    */
  def xirr(flows: List[(LocalDate, BigDecimal)]): Option[BigDecimal] = {
    val nonZeroFlows = flows.filter((_, amount) => amount.signum != 0)
    if (
      nonZeroFlows.isEmpty || nonZeroFlows
        .forall((_, amount) => amount > 0) || nonZeroFlows.forall((_, amount) => amount < 0)
    ) None
    else {
      val firstFlowDate       = nonZeroFlows.map((date, _) => date).min
      val flowsByElapsedYears = nonZeroFlows.map { case (date, amount) =>
        (ChronoUnit.DAYS.between(firstFlowDate, date).toDouble / DaysPerYear, amount.toDouble)
      }
      def npv(rate: Double) = flowsByElapsedYears.map { case (years, amount) =>
        amount / math.pow(1 + rate, years)
      }.sum
      def dnpv(rate: Double) = flowsByElapsedYears.map { case (years, amount) =>
        -years * amount / math.pow(1 + rate, years + 1)
      }.sum

      @tailrec def newton(rate: Double, iteration: Int): Option[Double] =
        if (iteration > 100 || rate <= -0.999999 || rate.isNaN || rate.isInfinite) None
        else {
          val netPresentValue = npv(rate)
          if (math.abs(netPresentValue) < 1e-7) Some(rate)
          else {
            val derivative = dnpv(rate)
            if (derivative == 0) None
            else newton(rate - netPresentValue / derivative, iteration + 1)
          }
        }

      @tailrec def bisect(lowerRate: Double, upperRate: Double, iteration: Int): Option[Double] = {
        val midpoint = (lowerRate + upperRate) / 2
        if (iteration > 200) Some(midpoint)
        else if (math.abs(npv(midpoint)) < 1e-7) Some(midpoint)
        else if (math.signum(npv(lowerRate)) == math.signum(npv(midpoint)))
          bisect(midpoint, upperRate, iteration + 1)
        else bisect(lowerRate, midpoint, iteration + 1)
      }

      newton(0.1, 0)
        .orElse(
          Option
            .when(math.signum(npv(-0.9999)) != math.signum(npv(10.0)))(())
            .flatMap(_ => bisect(-0.9999, 10.0, 0))
        )
        .map(BigDecimal(_))
    }
  }

  def volatility(daily: List[BigDecimal]): Option[BigDecimal] =
    Option
      .when(daily.size >= 2) {
        val returns        = daily.map(_.toDouble)
        val mean           = returns.sum / returns.size
        val sampleVariance = returns.map(x => (x - mean) * (x - mean)).sum / (returns.size - 1)
        math.sqrt(sampleVariance) * math.sqrt(DaysPerYear)
      }
      .flatMap(finite)

  /**
    * Largest peak-to-trough fall of the growth index, as a non-positive fraction.
    */
  def maxDrawdown(index: List[BigDecimal]): BigDecimal = {
    val (_, worstDrawdown) = index
      .foldLeft((BigDecimal(0), BigDecimal(0))) { case ((peak, worst), v) =>
        val newPeak = peak.max(v)
        (newPeak, if (newPeak.signum == 0) worst else worst.min(v / newPeak - 1))
      }
    worstDrawdown
  }

}
