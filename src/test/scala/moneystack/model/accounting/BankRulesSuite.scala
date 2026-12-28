package moneystack.model.accounting

import java.time.{Instant, LocalDate}
import java.util.UUID

import moneystack.model.text.Title

class BankRulesSuite extends munit.FunSuite {

  private val bank    = LedgerAccountId.assume(UUID.randomUUID())
  private val expense = LedgerAccountId.assume(UUID.randomUUID())

  private def transaction(description: String, amount: Long): BankTransaction =
    BankTransaction(
      BankTransactionId.assume(UUID.randomUUID()),
      bank,
      LocalDate.of(2026, 3, 1),
      Title.assume(description),
      amount,
      None,
      BankTransactionStatus.Uncategorized,
      None,
      None,
      None,
      None,
      None,
      Instant.EPOCH
    )

  private def rule(
      bankRuleConditions: List[BankRuleCondition],
      applyTo: BankRuleApplyTo = BankRuleApplyTo.Both,
      conjunction: Conjunction = Conjunction.All,
      priority: Int = 100,
      active: Boolean = true,
      createdAt: Instant = Instant.EPOCH
  ): BankRule =
    BankRule(
      BankRuleId.assume(UUID.randomUUID()),
      Title("rule"),
      priority,
      applyTo,
      conjunction,
      bankRuleConditions,
      expense,
      None,
      autoCategorize = true,
      active,
      createdAt
    )

  private def condition(
      bankRuleField: BankRuleField,
      bankRuleOperator: BankRuleOperator,
      value: String
  ) =
    BankRuleCondition(bankRuleField, bankRuleOperator, value)

  test("validation rejects empty, blank and mismatched conditions") {
    assert(BankRules.validate(Nil).isLeft)
    assert(
      BankRules
        .validate(List(condition(BankRuleField.Description, BankRuleOperator.Contains, "  ")))
        .isLeft
    )
    assert(
      BankRules
        .validate(List(condition(BankRuleField.Amount, BankRuleOperator.Contains, "10")))
        .isLeft
    )
    assert(
      BankRules
        .validate(List(condition(BankRuleField.Amount, BankRuleOperator.GreaterThan, "ten")))
        .isLeft
    )
    assert(
      BankRules
        .validate(List(condition(BankRuleField.Description, BankRuleOperator.LessThan, "x")))
        .isLeft
    )
    assertEquals(
      BankRules.validate(
        List(
          condition(BankRuleField.Amount, BankRuleOperator.GreaterThan, "1000"),
          condition(BankRuleField.Description, BankRuleOperator.StartsWith, "AWS")
        )
      ),
      Right(())
    )
  }

  test("description matching is case-insensitive") {
    val aws =
      rule(List(condition(BankRuleField.Description, BankRuleOperator.Contains, "amazon web")))
    assert(BankRules.matches(aws, transaction("AMAZON WEB SERVICES EMEA", -12_000)))
    assert(!BankRules.matches(aws, transaction("Amazon Marketplace", -12_000)))
    assert(
      BankRules.matches(
        rule(List(condition(BankRuleField.Description, BankRuleOperator.EndsWith, "emea"))),
        transaction("AWS EMEA", -1)
      )
    )
    assert(
      BankRules.matches(
        rule(List(condition(BankRuleField.Description, BankRuleOperator.Equals, "rent"))),
        transaction("RENT", -1)
      )
    )
  }

  test("amount conditions compare the absolute amount, direction is separate") {
    val big = rule(
      List(condition(BankRuleField.Amount, BankRuleOperator.GreaterThan, "10000")),
      applyTo = BankRuleApplyTo.Withdrawals
    )
    assert(BankRules.matches(big, transaction("x", -15_000)))
    assert(!BankRules.matches(big, transaction("x", 15_000)))
    assert(!BankRules.matches(big, transaction("x", -10_000)))
    assert(
      BankRules.matches(
        rule(List(condition(BankRuleField.Amount, BankRuleOperator.Equals, "500"))),
        transaction("x", 500)
      )
    )
  }

  test("all vs any") {
    val bankRuleConditions = List(
      condition(BankRuleField.Description, BankRuleOperator.Contains, "stripe"),
      condition(BankRuleField.Amount, BankRuleOperator.LessThan, "100")
    )
    assert(!BankRules.matches(rule(bankRuleConditions), transaction("STRIPE PAYOUT", 5_000)))
    assert(
      BankRules.matches(
        rule(bankRuleConditions, conjunction = Conjunction.Any),
        transaction("STRIPE PAYOUT", 5_000)
      )
    )
  }

  test("first match honours priority, then age, and skips inactive rules") {
    val bankRuleConditions =
      List(condition(BankRuleField.Description, BankRuleOperator.Contains, "uber"))
    val older   = rule(bankRuleConditions, priority = 10, createdAt = Instant.EPOCH)
    val newer   = rule(bankRuleConditions, priority = 10, createdAt = Instant.EPOCH.plusSeconds(5))
    val urgent  = rule(bankRuleConditions, priority = 1, active = false)
    val generic = rule(bankRuleConditions, priority = 50)
    assertEquals(
      BankRules
        .firstMatch(List(generic, newer, urgent, older), transaction("UBER TRIP", -2_300))
        .map(_.id),
      Some(older.id)
    )
    assertEquals(BankRules.firstMatch(List(generic), transaction("LYFT", -2_300)), None)
  }

}
