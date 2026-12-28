package moneystack.model.portfolio

import java.time.{LocalDate, YearMonth}
import java.time.temporal.ChronoUnit

import scala.math.BigDecimal.RoundingMode

import moneystack.model.money.CurrencyCode
import moneystack.model.text.Title

// ---------- Save-up goals ----------

final case class SaveUpInput(
    currentValue: BigDecimal,
    targetAmount: BigDecimal,
    targetDate: Option[LocalDate],
    monthlyContribution: BigDecimal,
    expectedAnnualReturn: BigDecimal
)

final case class SaveUpPoint(
    month: YearMonth,
    nominal: BigDecimal,
    optimistic: BigDecimal,
    pessimistic: BigDecimal,
    target: BigDecimal
)

/**
  * `health` is on_track, at_risk (within 90% of target), off_track, or not_applicable.
  */
final case class SaveUpOverview(
    progress: BigDecimal,
    health: String,
    projectedAtTargetDate: Option[BigDecimal],
    requiredMonthlyContribution: Option[BigDecimal],
    projectedCompletion: Option[LocalDate],
    trajectory: List[SaveUpPoint]
)

/**
  * Daily compounding over actual calendar days, contributions at the end of each month; optimistic
  * and pessimistic scenarios are the expected return plus and minus two points (pessimistic never
  * below zero).
  */
object SaveUp {

  val MaxMonths = 1200

  private def money(x: BigDecimal) = x.setScale(2, RoundingMode.HALF_EVEN)

  /**
    * End-of-month dates from `asOf`, `months` of them.
    */
  private def monthEnds(asOf: LocalDate, months: Int): List[LocalDate] = (1 to months).toList
    .map(i => YearMonth.from(asOf).plusMonths(i.toLong - 1).atEndOfMonth)
    .map(d => if (d.isBefore(asOf)) asOf else d)

  /**
    * Balance at each month end.
    */
  def path(
      current: BigDecimal,
      monthly: BigDecimal,
      annualReturn: BigDecimal,
      asOf: LocalDate,
      months: Int
  ): List[BigDecimal] = {
    val daily = annualReturn.toDouble / 365.0
    monthEnds(asOf, months)
      .scanLeft((asOf, current.toDouble)) { case ((prev, bal), end) =>
        val days = ChronoUnit.DAYS.between(prev, end).toDouble
        (end, bal * math.pow(1 + daily, days) + monthly.toDouble)
      }
      .drop(1)
      .map(p => BigDecimal(p._2))
  }

  def monthsBetween(from: LocalDate, to: LocalDate): Int =
    ChronoUnit.MONTHS.between(YearMonth.from(from), YearMonth.from(to)).toInt.max(0)

  def overview(saveUpInput: SaveUpInput, asOf: LocalDate): SaveUpOverview = {
    val progress =
      if (saveUpInput.targetAmount <= 0) BigDecimal(0)
      else
        (saveUpInput.currentValue / saveUpInput.targetAmount)
          .min(1)
          .setScale(4, RoundingMode.HALF_EVEN)
    saveUpInput.targetDate match {
      case Some(td) =>
        val months    = monthsBetween(asOf, td).min(MaxMonths)
        val projected =
          if (months == 0) saveUpInput.currentValue
          else
            path(
              saveUpInput.currentValue,
              saveUpInput.monthlyContribution,
              saveUpInput.expectedAnnualReturn,
              asOf,
              months
            ).last
        val health =
          if (saveUpInput.targetAmount <= 0) "not_applicable"
          else if (projected >= saveUpInput.targetAmount) "on_track"
          else if (projected >= saveUpInput.targetAmount * BigDecimal("0.9")) "at_risk"
          else "off_track"
        SaveUpOverview(
          progress,
          health,
          Some(money(projected)),
          Some(money(requiredMonthly(saveUpInput, asOf, months))),
          completion(saveUpInput, asOf),
          trajectory(saveUpInput, asOf, months)
        )
      case None =>
        val done   = completion(saveUpInput, asOf)
        val months = done.fold(MaxMonths.min(120))(d => monthsBetween(asOf, d).max(1))
        SaveUpOverview(
          progress,
          if (saveUpInput.targetAmount <= 0) "not_applicable"
          else if (done.isDefined) "on_track"
          else "off_track",
          None,
          None,
          done,
          trajectory(saveUpInput, asOf, months)
        )
    }
  }

  /**
    * The contribution that reaches the target by the deadline: FV is linear in the contribution.
    */
  def requiredMonthly(saveUpInput: SaveUpInput, asOf: LocalDate, months: Int): BigDecimal =
    if (months <= 0) (saveUpInput.targetAmount - saveUpInput.currentValue).max(0)
    else {
      val withNothing =
        path(
          saveUpInput.currentValue,
          BigDecimal(0),
          saveUpInput.expectedAnnualReturn,
          asOf,
          months
        ).last
      val perUnit =
        path(BigDecimal(0), BigDecimal(1), saveUpInput.expectedAnnualReturn, asOf, months).last
      ((saveUpInput.targetAmount - withNothing) / perUnit).max(0)
    }

  /**
    * The month end at which the nominal path first reaches the target, within the horizon.
    */
  def completion(saveUpInput: SaveUpInput, asOf: LocalDate): Option[LocalDate] =
    if (saveUpInput.currentValue >= saveUpInput.targetAmount) Some(asOf)
    else
      path(
        saveUpInput.currentValue,
        saveUpInput.monthlyContribution,
        saveUpInput.expectedAnnualReturn,
        asOf,
        MaxMonths
      )
        .zip(monthEnds(asOf, MaxMonths))
        .collectFirst { case (bal, d) if bal >= saveUpInput.targetAmount => d }

  def trajectory(saveUpInput: SaveUpInput, asOf: LocalDate, months: Int): List[SaveUpPoint] =
    if (months <= 0) Nil
    else {
      val two     = BigDecimal("0.02")
      val nominal =
        path(
          saveUpInput.currentValue,
          saveUpInput.monthlyContribution,
          saveUpInput.expectedAnnualReturn,
          asOf,
          months
        )
      val up =
        path(
          saveUpInput.currentValue,
          saveUpInput.monthlyContribution,
          saveUpInput.expectedAnnualReturn + two,
          asOf,
          months
        )
      val down = path(
        saveUpInput.currentValue,
        saveUpInput.monthlyContribution,
        (saveUpInput.expectedAnnualReturn - two).max(0),
        asOf,
        months
      )
      monthEnds(asOf, months).zip(nominal.zip(up).zip(down)).map { case (d, ((n, o), p)) =>
        SaveUpPoint(
          YearMonth.from(d),
          money(n),
          money(o),
          money(p),
          money(saveUpInput.targetAmount)
        )
      }
    }

}

// ---------- Financial independence ----------

/**
  * Inputs in today's money. Returns are nominal and deflated by `inflation`; the FI number is
  * annual expenses over the safe withdrawal rate.
  */
final case class FireInput(
    currentPortfolio: BigDecimal,
    annualExpenses: BigDecimal,
    annualSavings: BigDecimal,
    expectedReturn: BigDecimal,
    returnVolatility: BigDecimal,
    inflation: BigDecimal,
    withdrawalRate: BigDecimal,
    currentAge: Int,
    retirementAge: Option[Int],
    horizonAge: Int,
    simulations: Int,
    seed: Long
)

final case class FireYear(
    age: Int,
    start: BigDecimal,
    contribution: BigDecimal,
    growth: BigDecimal,
    withdrawal: BigDecimal,
    end: BigDecimal
)

final case class FirePercentiles(age: Int, p10: BigDecimal, p50: BigDecimal, p90: BigDecimal)

/**
  * `successRate`: share of simulations whose money lasts to the horizon when retiring at
  * `retireAt`.
  */
final case class FireResult(
    fireNumber: BigDecimal,
    realReturn: BigDecimal,
    fiAge: Option[Int],
    yearsToFi: Option[Int],
    retireAt: Int,
    projection: List[FireYear],
    successRate: BigDecimal,
    reachedFiRate: BigDecimal,
    percentiles: List[FirePercentiles]
)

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
  ): List[FireYear] =
    returns.zipWithIndex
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
      ._1
      .toList

}

// ---------- Loans ----------

final case class LoanInstallment(
    number: Int,
    date: LocalDate,
    payment: BigDecimal,
    interest: BigDecimal,
    principal: BigDecimal,
    balance: BigDecimal
)

/**
  * A payment of a loan that is still to come. `number` counts from the first payment of the loan,
  * and `balance` is what is owed after it.
  */
final case class UpcomingLoanPayment(
    liabilityId: LiabilityId,
    name: Title,
    currency: CurrencyCode,
    number: Int,
    due: LocalDate,
    amount: BigDecimal,
    interest: BigDecimal,
    principal: BigDecimal,
    balance: BigDecimal
)

/**
  * Amortisation with monthly payments one month apart from the anchor.
  */
object Amortization {

  private def money(x: BigDecimal) = x.setScale(2, RoundingMode.HALF_EVEN)

  /**
    * The constant payment of an annuity.
    */
  def monthlyPayment(principal: BigDecimal, annualRate: BigDecimal, months: Int): BigDecimal =
    if (months <= 0) principal
    else if (annualRate == 0) money(principal / months)
    else {
      val r = (annualRate / 12).toDouble
      money(principal * BigDecimal(r / (1 - math.pow(1 + r, -months.toDouble))))
    }

  /**
    * What `loan` costs each month without extra payments; with fixed principal, the first month, as
    * later ones cost less.
    */
  def monthlyPayment(loan: Liability): BigDecimal = loan.repayment match {
    case Repayment.Annuity        => monthlyPayment(loan.principal, loan.annualRate, loan.termMonths)
    case Repayment.FixedPrincipal => fixedPrincipal(loan) + interestFor(loan, loan.principal)
  }

  /**
    * Rounded up, so that the last payment is a little smaller rather than one payment more.
    */
  private def fixedPrincipal(loan: Liability): BigDecimal =
    (loan.principal / loan.termMonths).setScale(2, RoundingMode.CEILING)

  /**
    * A month's interest on `balance`.
    */
  private def interestFor(loan: Liability, balance: BigDecimal): BigDecimal = money(
    balance * loan.annualRate / 12
  )

  /**
    * Remaining payments from a balance known on `anchor`, with the original contractual payment.
    */
  def schedule(
      balance: BigDecimal,
      annualRate: BigDecimal,
      payment: BigDecimal,
      extra: BigDecimal,
      anchor: LocalDate,
      maxPayments: Int
  ): Iterator[LoanInstallment] =
    rows(balance, annualRate, anchor, maxPayments)(interest => payment + extra - interest)

  /**
    * `principalFor` says how much principal a month pays, given its interest. Each month is only
    * calculated when it is asked for: a balance needs those until its day, and a loan can have
    * hundreds more.
    */
  private def rows(
      balance: BigDecimal,
      annualRate: BigDecimal,
      anchor: LocalDate,
      maxPayments: Int
  )(
      principalFor: BigDecimal => BigDecimal
  ): Iterator[LoanInstallment] = {
    val r = annualRate / 12

    // The number of the month and what is owed before it, None after the last one
    Iterator.unfold(Option(1 -> money(balance))) {
      _.filter((month, owed) => owed.signum > 0 && month <= maxPayments).map { (month, owed) =>
        val interest        = money(owed * r)
        val principal       = principalFor(interest).min(owed).max(0)
        val loanInstallment = LoanInstallment(
          month,
          anchor.plusMonths(month.toLong),
          money(interest + principal),
          interest,
          money(principal),
          money(owed - principal)
        )
        // A loan that only pays interest never ends. `signum`, and not `principal == 0`: for an amount with cents, Scala
        // answers that by catching an exception, which took longer than the rest of the month
        val nextMonth =
          Option.when(principal.signum != 0)((month + 1) -> loanInstallment.balance)
        (loanInstallment, nextMonth)
      }
    }
  }

  private def rowsFrom(
      loan: Liability,
      balance: BigDecimal,
      anchor: LocalDate
  ): Iterator[LoanInstallment] = {
    val max = loan.termMonths + 600
    loan.repayment match {
      case Repayment.Annuity =>
        schedule(
          balance,
          loan.annualRate,
          monthlyPayment(loan),
          loan.extraMonthlyPayment,
          anchor,
          max
        )
      case Repayment.FixedPrincipal =>
        rows(balance, loan.annualRate, anchor, max)(_ =>
          fixedPrincipal(loan) + loan.extraMonthlyPayment
        )
    }
  }

  def forLiability(loan: Liability): List[LoanInstallment] =
    rowsFrom(loan, loan.principal, loan.startDate).toList

  /**
    * Balance on `date`, from the latest statement on or before it, else from origination. If
    * payments were recorded since then (and before the next statement), the balance goes down by
    * their principal and nothing else; otherwise the loan is taken to be paid as scheduled. So a
    * loan that has run for years needs a statement before its first recorded payment.
    */
  def balanceOn(
      loan: Liability,
      statements: List[LiabilityStatement],
      date: LocalDate,
      payments: List[LoanPayment] = Nil
  ): BigDecimal =
    if (date.isBefore(loan.startDate)) BigDecimal(0)
    else {
      val (knownLiabilityStatements, laterLiabilityStatements) =
        statements.partition(!_.date.isAfter(date))
      val latest            = knownLiabilityStatements.maxByOption(_.date)
      val next              = laterLiabilityStatements.map(_.date).minOption
      val (anchor, balance) =
        latest.fold((loan.startDate, loan.principal))(s => (s.date, s.balance))
      // A statement is the balance as its day ends, so it includes that day's payments.
      val since = payments.filter(p =>
        (latest.isEmpty || p.date.isAfter(anchor)) && next.forall(p.date.isBefore)
      )
      if (since.nonEmpty)
        money((balance - since.filter(!_.date.isAfter(date)).map(_.principal).sum).max(0))
      else
        rowsFrom(loan, balance, anchor)
          .takeWhile(!_.date.isAfter(date))
          .foldLeft(money(balance))((_, loanInstallment) => loanInstallment.balance)
    }

  /**
    * The payments of `loan` due from `from` until `until`, until it is paid off. They are due each
    * month on the day the loan started. A recorded payment settles the due date it is nearest to
    * (the earlier one when it is as near to both), so a loan paid some days early doesn't show that
    * payment again.
    */
  def upcoming(
      loan: Liability,
      statements: List[LiabilityStatement],
      payments: List[LoanPayment],
      from: LocalDate,
      until: LocalDate
  ): List[UpcomingLoanPayment] = {
    val settled = payments.map(payment => nearestDue(loan, payment.date)).toSet
    // Each date is counted from the start: a month after 28 February is 28 March, not the 31st
    def unsettled =
      Iterator
        .from(1)
        .map(number => (number, loan.startDate.plusMonths(number.toLong)))
        .dropWhile((_, due) => due.isBefore(from))
        .filterNot((number, _) => settled(number))
    unsettled.nextOption().filter(_ => loan.active).toList.flatMap { (_, first) =>
      val before = first.minusDays(1)
      unsettled
        .zip(rowsFrom(loan, balanceOn(loan, statements, before, payments), before))
        .takeWhile { case ((_, due), _) => !due.isAfter(until) }
        .map { case ((number, due), loanInstallment) =>
          UpcomingLoanPayment(
            loan.id,
            loan.name,
            loan.currency,
            number,
            due,
            loanInstallment.payment,
            loanInstallment.interest,
            loanInstallment.principal,
            loanInstallment.balance
          )
        }
        .toList
    }
  }

  /**
    * The number of the due date nearest to `date`; the first payment is due a month after the
    * start.
    */
  private def nearestDue(loan: Liability, date: LocalDate): Int = {
    val months = ChronoUnit.MONTHS.between(loan.startDate, date).toInt
    List(months, months + 1)
      .filter(_ >= 1)
      .minByOption(number =>
        ChronoUnit.DAYS.between(loan.startDate.plusMonths(number.toLong), date).abs
      )
      .getOrElse(1)
  }

  /**
    * What a payment on `date` is made against: the latest statement (or the principal) less the
    * principal of the payments recorded since. Not [[balanceOn]], which before the first recorded
    * payment takes off the projected ones, that day's included.
    */
  def owedBefore(
      loan: Liability,
      statements: List[LiabilityStatement],
      date: LocalDate,
      payments: List[LoanPayment]
  ): BigDecimal = {
    val latest = statements.filter(!_.date.isAfter(date)).maxByOption(_.date)
    val since  =
      payments.filter(p => !p.date.isAfter(date) && latest.forall(s => p.date.isAfter(s.date)))
    money((latest.fold(loan.principal)(_.balance) - since.map(_.principal).sum).max(0))
  }

  /**
    * Divides a payment of `amount` over principal, interest and fees. What isn't given is worked
    * out: no fees, a month's interest on `balance`, and the rest is principal. `None` if the parts
    * don't add up to the amount, one is negative, or more principal is paid than is owed.
    */
  def splitPayment(
      loan: Liability,
      balance: BigDecimal,
      amount: BigDecimal,
      principal: Option[BigDecimal],
      interest: Option[BigDecimal],
      fees: Option[BigDecimal]
  ): Option[(BigDecimal, BigDecimal, BigDecimal)] = {
    val fee  = fees.getOrElse(BigDecimal(0))
    val left = amount - fee
    val int  =
      interest.orElse(principal.map(left - _)).getOrElse(interestFor(loan, balance).min(left))
    val main = principal.getOrElse(left - int)
    Option.when(
      amount > 0 && List(main, int, fee).forall(
        _ >= 0
      ) && main + int + fee == amount && main <= balance
    )((main, int, fee))
  }

}

// ---------- Vehicles ----------

/**
  * Declining-balance depreciation by vehicle class: year n loses the class's n-th rate (scaled by
  * the pace), 4% a year after the curve ends, and part years lose a pro-rata share.
  */
object Depreciation {

  val TailRatePct = 4

  def value(
      purchasePrice: BigDecimal,
      purchased: LocalDate,
      vehicleClass: VehicleClass,
      depreciationPace: DepreciationPace,
      on: LocalDate
  ): BigDecimal =
    if (!on.isAfter(purchased)) purchasePrice
    else {
      val days            = ChronoUnit.DAYS.between(purchased, on).toDouble
      val fullYears       = (days / 365.25).toInt
      val partial         = days / 365.25 - fullYears
      def rate(year: Int) =
        vehicleClass.curve
          .lift(year)
          .getOrElse(TailRatePct)
          .toDouble / 100 * depreciationPace.multiplier.toDouble
      val afterFull =
        (0 until fullYears).foldLeft(purchasePrice.toDouble)((v, y) => v * (1 - rate(y)).max(0))
      BigDecimal(afterFull * (1 - rate(fullYears) * partial).max(0))
        .setScale(2, RoundingMode.HALF_EVEN)
    }

}
