package moneystack.model.portfolio

import scala.math.BigDecimal.RoundingMode

import moneystack.model.error.PortfolioError

object Fire {

  private def money(x: Double) = BigDecimal(x).setScale(2, RoundingMode.HALF_EVEN)

  def realReturn(nominal: BigDecimal, inflation: BigDecimal): BigDecimal =
    (1 + nominal) / (1 + inflation) - 1

  def validate(fireInput: FireInput): Either[PortfolioError, Unit] = {
    def need(ok: Boolean, message: String) =
      Either.cond(ok, (), PortfolioError.InvalidInput(message))
    for {
      _ <- need(
             fireInput.withdrawalRate > 0 && fireInput.withdrawalRate < 1,
             "withdrawal rate must be between 0 and 1"
           )
      _ <- need(fireInput.annualExpenses > 0, "annual expenses must be positive")
      _ <-
        need(
          fireInput.currentAge >= 0 && fireInput.horizonAge > fireInput.currentAge && fireInput.horizonAge <= 120,
          "horizon age must be after the current age (max 120)"
        )
      _ <- need(
             fireInput.retirementAge.forall(a =>
               a >= fireInput.currentAge && a <= fireInput.horizonAge
             ),
             "retirement age must lie between the current and horizon ages"
           )
      _ <- need(
             fireInput.simulations >= 0 && fireInput.simulations <= MaxSimulations,
             s"simulations must be between 0 and $MaxSimulations"
           )
      _ <- need(fireInput.returnVolatility >= 0, "volatility must not be negative")
    } yield ()
  }

  def run(fireInput: FireInput): FireResult = {
    val fireNumber = fireInput.annualExpenses / fireInput.withdrawalRate
    val real       = realReturn(fireInput.expectedReturn, fireInput.inflation).toDouble
    val years      = fireInput.horizonAge - fireInput.currentAge

    // Deterministic accumulation: the first age whose opening balance covers the FI number.
    val balances = (0 to years)
      .scanLeft(fireInput.currentPortfolio.toDouble)((b, _) =>
        b * (1 + real) + fireInput.annualSavings.toDouble
      )
      .toList
    val fiAge = balances.zipWithIndex.collectFirst {
      case (b, i) if b >= fireNumber.toDouble => fireInput.currentAge + i
    }
    val retireAt = fireInput.retirementAge.orElse(fiAge).getOrElse(fireInput.horizonAge)

    val projection = simulatePath(fireInput, retireAt, List.fill(years)(real))

    val random        = new scala.util.Random(fireInput.seed)
    val simulatedRuns = (1 to fireInput.simulations).toList.map { _ =>
      simulateEnds(
        fireInput,
        retireAt,
        years,
        () => real + fireInput.returnVolatility.toDouble * random.nextGaussian()
      )
    }
    val success =
      if (simulatedRuns.isEmpty) BigDecimal(0)
      else BigDecimal(simulatedRuns.count(_.lasted).toDouble / simulatedRuns.size)
    val reachedFi =
      if (simulatedRuns.isEmpty) BigDecimal(0)
      else
        BigDecimal(
          simulatedRuns
            .count(_.reachedFi(fireNumber.toDouble, retireAt - fireInput.currentAge))
            .toDouble / simulatedRuns.size
        )
    val pct = (0 until years).toList.map { i =>
      val ends         = simulatedRuns.map(_.ends(i)).sorted
      def q(p: Double) =
        if (ends.isEmpty) BigDecimal(0) else money(ends(((ends.size - 1) * p).round.toInt))
      FirePercentiles(fireInput.currentAge + i + 1, q(0.1), q(0.5), q(0.9))
    }

    FireResult(
      fireNumber.setScale(2, RoundingMode.HALF_EVEN),
      realReturn(fireInput.expectedReturn, fireInput.inflation).setScale(6, RoundingMode.HALF_EVEN),
      fiAge,
      fiAge.map(_ - fireInput.currentAge),
      retireAt,
      projection,
      success.setScale(4, RoundingMode.HALF_EVEN),
      reachedFi.setScale(4, RoundingMode.HALF_EVEN),
      pct
    )
  }

  // Each one is calculated while the client waits
  private val MaxSimulations = 5_000

  /**
    * The balance at the end of each year. Not the rows: thousands of runs would fill the memory.
    */
  private final class SimulatedRun(val ends: Array[Double], val lasted: Boolean) {

    def reachedFi(fireNumber: Double, yearsToRetire: Int): Boolean =
      yearsToRetire <= 0 || ends.lift(yearsToRetire - 1).exists(_ >= fireNumber)

  }

  /**
    * One year: saves until `retireAt`, then withdraws expenses. Below zero when the money runs out.
    */
  private final class SimulatedYear(
      in: FireInput,
      retireAt: Int,
      index: Int,
      start: Double,
      r: Double
  ) {

    val retired: Boolean     = in.currentAge + index >= retireAt
    val contribution: Double = if (retired) 0.0 else in.annualSavings.toDouble
    val withdrawal: Double   = if (retired) in.annualExpenses.toDouble else 0.0
    val growth: Double       = start * r
    val left: Double         = start + growth + contribution - withdrawal
    val end: Double          = left.max(0.0)
    val lasted: Boolean      = !retired || left > 0

  }

  private def simulateEnds(
      fireInput: FireInput,
      retireAt: Int,
      years: Int,
      nextReturn: () => Double
  ): SimulatedRun = {
    val ends    = new Array[Double](years)
    var balance = fireInput.currentPortfolio.toDouble
    var lasted  = true
    (0 until years).foreach { i =>
      val simulatedYear = SimulatedYear(fireInput, retireAt, i, balance, nextReturn())
      balance = simulatedYear.end
      lasted = lasted && simulatedYear.lasted
      ends(i) = money(balance).toDouble
    }
    SimulatedRun(ends, lasted)
  }

  private def simulatePath(
      fireInput: FireInput,
      retireAt: Int,
      returns: List[Double]
  ): List[FireYear] = {
    val (projection, _) = returns.zipWithIndex
      .foldLeft((Vector.empty[FireYear], fireInput.currentPortfolio.toDouble)) {
        case ((fireYears, bal), (r, i)) =>
          val simulatedYear = SimulatedYear(fireInput, retireAt, i, bal, r)
          (
            fireYears :+ FireYear(
              fireInput.currentAge + i,
              money(bal),
              money(simulatedYear.contribution),
              money(simulatedYear.growth),
              money(simulatedYear.withdrawal),
              money(simulatedYear.end)
            ),
            simulatedYear.end
          )
      }
    projection.toList
  }

}
