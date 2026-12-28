package moneystack.model.portfolio

import java.time.{Instant, LocalDate}
import java.util.UUID

import moneystack.model.money.CurrencyCode
import moneystack.model.portfolio.PortfolioApi
import moneystack.model.text.Title
import resourceserver.model.jose.Subject

/**
  * Fixed-principal loans, recorded payments, and the price change of watched assets.
  */
class LoanPaymentsSuite extends munit.FunSuite {

  private def date(month: Int, day: Int) = LocalDate.of(2026, month, day)

  private val loan = Liability(
    LiabilityId.assume(UUID.randomUUID()),
    Subject.assume(UUID.randomUUID().toString),
    LiabilityKind.Personal,
    Title("Loan"),
    CurrencyCode.USD,
    BigDecimal(12_000),
    BigDecimal("0.12"),
    12,
    date(1, 1),
    BigDecimal(0),
    None,
    active = true,
    Instant.EPOCH
  )

  private def payment(date: LocalDate, principal: Int, interest: Int = 0) =
    LoanPayment(
      LoanPaymentId.assume(UUID.randomUUID()),
      loan.id,
      date,
      BigDecimal(principal),
      BigDecimal(interest),
      BigDecimal(0),
      Instant.EPOCH
    )

  test("fixed principal: the same principal each month, less interest each time") {
    val loanInstallments =
      Amortization.forLiability(loan.copy(repayment = Repayment.FixedPrincipal))
    assertEquals(loanInstallments.size, 12)
    assertEquals(loanInstallments.map(_.principal).distinct, List(BigDecimal("1000.00")))
    assertEquals(
      loanInstallments.take(3).map(_.payment),
      List(BigDecimal("1120.00"), BigDecimal("1110.00"), BigDecimal("1100.00"))
    )
    assertEquals(loanInstallments.last.balance, BigDecimal("0.00"))
    assertEquals(
      Amortization.monthlyPayment(loan.copy(repayment = Repayment.FixedPrincipal)),
      BigDecimal("1120.00")
    )
  }

  test("principal that doesn't divide evenly is still paid off within the term") {
    val loanInstallments = Amortization.forLiability(
      loan.copy(principal = BigDecimal(100), termMonths = 3, repayment = Repayment.FixedPrincipal)
    )
    assertEquals(
      loanInstallments.map(_.principal),
      List(BigDecimal("33.34"), BigDecimal("33.34"), BigDecimal("33.32"))
    )
  }

  test("recorded payments lower the balance by their principal only, instead of the schedule") {
    val payments = List(payment(date(2, 1), 500, 120), payment(date(3, 1), 700, 115))
    assertEquals(
      List(date(1, 15), date(2, 1), date(2, 28), date(3, 1), date(12, 1))
        .map(Amortization.balanceOn(loan, Nil, _, payments)),
      List("12000.00", "11500.00", "11500.00", "10800.00", "10800.00").map(BigDecimal(_))
    )
  }

  test("a statement resets the balance; payments up to its day are already in it") {
    val payments            = List(payment(date(2, 1), 500), payment(date(6, 1), 900))
    val liabilityStatements = List(LiabilityStatement(loan.id, date(3, 1), BigDecimal(8_000)))
    assertEquals(
      Amortization.balanceOn(loan, liabilityStatements, date(2, 15), payments),
      BigDecimal("11500.00")
    )
    assertEquals(
      Amortization.balanceOn(loan, liabilityStatements, date(5, 1), payments),
      BigDecimal("8000.00")
    )
    assertEquals(
      Amortization.balanceOn(loan, liabilityStatements, date(6, 1), payments),
      BigDecimal("7100.00")
    )
  }

  test("a payment is made against what was owed before it, not the projection for that day") {
    val liabilityStatements = List(LiabilityStatement(loan.id, date(3, 1), BigDecimal(8_000)))
    assertEquals(Amortization.owedBefore(loan, Nil, date(2, 1), Nil), BigDecimal("12000.00"))
    assertEquals(
      Amortization.owedBefore(loan, Nil, date(3, 1), List(payment(date(2, 1), 500))),
      BigDecimal("11500.00")
    )
    assertEquals(
      Amortization
        .owedBefore(loan, liabilityStatements, date(4, 1), List(payment(date(2, 1), 500))),
      BigDecimal("8000.00")
    )
  }

  private def split(
      amount: Int,
      principal: Option[Int] = None,
      interest: Option[Int] = None,
      fees: Option[Int] = None
  ) =
    Amortization
      .splitPayment(
        loan,
        BigDecimal(12_000),
        BigDecimal(amount),
        principal.map(BigDecimal(_)),
        interest.map(BigDecimal(_)),
        fees.map(BigDecimal(_))
      )
      .map((p, i, f) => (p.toInt, i.toInt, f.toInt))

  test("the parts left out are worked out: a month's interest, then principal") {
    assertEquals(split(1_000), Some((880, 120, 0)))
    assertEquals(split(1_000, fees = Some(30)), Some((850, 120, 30)))
    assertEquals(split(1_000, principal = Some(900)), Some((900, 100, 0)))
    assertEquals(split(50), Some((0, 50, 0)), "less than the interest pays no principal")
  }

  test("refused: parts that don't add up, are negative, or pay more than is owed") {
    assertEquals(split(1_000, principal = Some(500), interest = Some(100)), None)
    assertEquals(split(100, principal = Some(200)), None)
    assertEquals(split(10, fees = Some(20)), None)
    assertEquals(split(0), None)
    assertEquals(split(13_000, interest = Some(0)), None)
  }

  test("a watched asset shows its latest price and the change since the quote before") {
    val asset = Asset(
      AssetId.assume(UUID.randomUUID()),
      Symbol("ACME"),
      Title("Acme"),
      AssetKind.Equity,
      CurrencyCode.USD,
      Instant.EPOCH,
      shared = true
    )
    def quote(day: Int, price: Int) = Quote(asset.id, date(1, day), BigDecimal(price))
    val watched                     = PortfolioApi.watched(asset, Instant.EPOCH, List(quote(2, 100), quote(5, 110)))
    assertEquals(
      (watched.price, watched.priceDate, watched.changePct),
      (Some(BigDecimal(110)), Some(date(1, 5)), Some(BigDecimal("10.00")))
    )
    assertEquals(PortfolioApi.watched(asset, Instant.EPOCH, Nil).price, None)
  }

  // ---- upcoming ----

  private def upcoming(
      from: LocalDate,
      until: LocalDate,
      loan: Liability = loan,
      statements: List[LiabilityStatement] = Nil,
      payments: List[LoanPayment] = Nil
  ) = Amortization.upcoming(loan, statements, payments, from, until)

  test("the next payments are those of the loan's own schedule, today and the last day included") {
    val expected = Amortization.forLiability(loan).slice(2, 5)
    assertEquals(
      upcoming(date(4, 1), date(6, 1)).map(p => (p.number, p.due, p.amount, p.interest, p.balance)),
      expected.map(i => (i.number, i.date, i.payment, i.interest, i.balance))
    )
    assertEquals(upcoming(date(4, 2), date(4, 30)), Nil)
  }

  test("a loan from the 31st is due on the last day of a short month, and on the 31st after it") {
    assertEquals(
      upcoming(date(2, 1), date(4, 30), loan.copy(startDate = date(1, 31))).map(_.due),
      List(date(2, 28), date(3, 31), date(4, 30))
    )
  }

  test("a recorded payment settles the due date it is nearest to, and lowers what comes after") {
    def due(payments: LoanPayment*) =
      upcoming(date(2, 20), date(4, 1), payments = payments.toList).map(p => (p.due, p.interest))
    assertEquals(
      due(payment(date(2, 1), 2_000)),
      List((date(3, 1), BigDecimal("100.00")), (date(4, 1), BigDecimal("90.34")))
    )
    assertEquals(
      due(payment(date(2, 1), 1_000), payment(date(2, 19), 1_000)),
      List((date(4, 1), BigDecimal("100.00"))),
      "March was paid ten days early"
    )
  }

  test("the balance of a statement counts, and a loan that is paid off, stopped or over has no payments") {
    def statement(balance: Int) =
      List(LiabilityStatement(loan.id, date(3, 15), BigDecimal(balance)))
    assertEquals(
      upcoming(date(3, 20), date(12, 31), statements = statement(1_500)).map(_.balance),
      List(BigDecimal("448.81"), BigDecimal("0.00"))
    )
    assertEquals(upcoming(date(3, 20), date(12, 31), statements = statement(0)), Nil)
    assertEquals(upcoming(date(3, 20), date(12, 31), loan.copy(active = false)), Nil)
    assertEquals(upcoming(LocalDate.of(2028, 1, 1), LocalDate.of(2028, 12, 31)), Nil)
  }

}
