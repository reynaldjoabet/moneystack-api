package moneystack.model.portfolio

import java.time.temporal.ChronoUnit
import java.time.LocalDate

import scala.math.BigDecimal.RoundingMode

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
      val monthlyRate = (annualRate / 12).toDouble
      money(principal * BigDecimal(monthlyRate / (1 - math.pow(1 + monthlyRate, -months.toDouble))))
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
    val monthlyRate = annualRate / 12

    // The number of the month and what is owed before it, None after the last one
    Iterator.unfold(Option(1 -> money(balance))) {
      _.filter((month, owed) => owed.signum > 0 && month <= maxPayments).map { (month, owed) =>
        val interest        = money(owed * monthlyRate)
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
