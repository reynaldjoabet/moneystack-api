package moneystack.model.portfolio

import java.time.{Instant, LocalDate}
import java.util.UUID

import moneystack.model.money.CurrencyCode
import moneystack.model.Title
import resourceserver.model.jose.Subject

class AmortizationSuite extends munit.FunSuite {

  private def loan(rate: String, months: Int, extra: Int = 0) =
    Liability(
      LiabilityId.assume(UUID.randomUUID()),
      Subject.assume(UUID.randomUUID().toString),
      LiabilityKind.Mortgage,
      Title("Home"),
      CurrencyCode.USD,
      BigDecimal(100_000),
      BigDecimal(rate),
      months,
      LocalDate.of(2026, 1, 1),
      BigDecimal(extra),
      None,
      true,
      Instant.EPOCH
    )

  test("annuity payment and a schedule that pays off on time") {
    val mortgage = loan("0.06", 360)
    assertEquals(
      Amortization.monthlyPayment(mortgage.principal, mortgage.annualRate, 360),
      BigDecimal("599.55")
    )
    val loanInstallments = Amortization.forLiability(mortgage)
    assert(
      loanInstallments.size <= 361 && loanInstallments.size >= 359,
      loanInstallments.size.toString
    )
    assertEquals(loanInstallments.last.balance, BigDecimal("0.00"))
    assertEquals(
      Amortization.monthlyPayment(BigDecimal(1200), BigDecimal(0), 12),
      BigDecimal("100.00")
    )
  }

  test("extra payments shorten the loan; statements re-anchor the balance") {
    val mortgage = loan("0.06", 360, extra = 400)
    assert(Amortization.forLiability(mortgage).size < 200)
    val stated = List(LiabilityStatement(mortgage.id, LocalDate.of(2027, 1, 1), BigDecimal(50_000)))
    assertEquals(
      Amortization.balanceOn(mortgage, stated, LocalDate.of(2027, 1, 1)),
      BigDecimal("50000.00")
    )
    assert(Amortization.balanceOn(mortgage, stated, LocalDate.of(2027, 3, 1)) < BigDecimal(50_000))
    assertEquals(Amortization.balanceOn(mortgage, Nil, LocalDate.of(2025, 12, 1)), BigDecimal(0))
  }

}
