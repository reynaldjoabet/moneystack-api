package moneystack.model.accounting

import java.time.{Instant, LocalDate}
import java.util.UUID

import moneystack.model.text.Title

class BankRulesSuite extends munit.FunSuite {

  private val bank    = AccountId.assume(UUID.randomUUID())
  private val expense = AccountId.assume(UUID.randomUUID())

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
      ruleConditions: List[RuleCondition],
      applyTo: RuleApplyTo = RuleApplyTo.Both,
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
      ruleConditions,
      expense,
      None,
      autoCategorize = true,
      active,
      createdAt
    )

  private def condition(ruleField: RuleField, ruleOperator: RuleOperator, value: String) =
    RuleCondition(ruleField, ruleOperator, value)

  test("validation rejects empty, blank and mismatched conditions") {
    assert(BankRules.validate(Nil).isLeft)
    assert(
      BankRules.validate(List(condition(RuleField.Description, RuleOperator.Contains, "  "))).isLeft
    )
    assert(
      BankRules.validate(List(condition(RuleField.Amount, RuleOperator.Contains, "10"))).isLeft
    )
    assert(
      BankRules.validate(List(condition(RuleField.Amount, RuleOperator.GreaterThan, "ten"))).isLeft
    )
    assert(
      BankRules.validate(List(condition(RuleField.Description, RuleOperator.LessThan, "x"))).isLeft
    )
    assertEquals(
      BankRules.validate(
        List(
          condition(RuleField.Amount, RuleOperator.GreaterThan, "1000"),
          condition(RuleField.Description, RuleOperator.StartsWith, "AWS")
        )
      ),
      Right(())
    )
  }

  test("description matching is case-insensitive") {
    val aws = rule(List(condition(RuleField.Description, RuleOperator.Contains, "amazon web")))
    assert(BankRules.matches(aws, transaction("AMAZON WEB SERVICES EMEA", -12_000)))
    assert(!BankRules.matches(aws, transaction("Amazon Marketplace", -12_000)))
    assert(
      BankRules.matches(
        rule(List(condition(RuleField.Description, RuleOperator.EndsWith, "emea"))),
        transaction("AWS EMEA", -1)
      )
    )
    assert(
      BankRules.matches(
        rule(List(condition(RuleField.Description, RuleOperator.Equals, "rent"))),
        transaction("RENT", -1)
      )
    )
  }

  test("amount conditions compare the absolute amount, direction is separate") {
    val big = rule(
      List(condition(RuleField.Amount, RuleOperator.GreaterThan, "10000")),
      applyTo = RuleApplyTo.Withdrawals
    )
    assert(BankRules.matches(big, transaction("x", -15_000)))
    assert(!BankRules.matches(big, transaction("x", 15_000)))
    assert(!BankRules.matches(big, transaction("x", -10_000)))
    assert(
      BankRules.matches(
        rule(List(condition(RuleField.Amount, RuleOperator.Equals, "500"))),
        transaction("x", 500)
      )
    )
  }

  test("all vs any") {
    val ruleConditions = List(
      condition(RuleField.Description, RuleOperator.Contains, "stripe"),
      condition(RuleField.Amount, RuleOperator.LessThan, "100")
    )
    assert(!BankRules.matches(rule(ruleConditions), transaction("STRIPE PAYOUT", 5_000)))
    assert(
      BankRules.matches(
        rule(ruleConditions, conjunction = Conjunction.Any),
        transaction("STRIPE PAYOUT", 5_000)
      )
    )
  }

  test("first match honours priority, then age, and skips inactive rules") {
    val ruleConditions = List(condition(RuleField.Description, RuleOperator.Contains, "uber"))
    val older          = rule(ruleConditions, priority = 10, createdAt = Instant.EPOCH)
    val newer          = rule(ruleConditions, priority = 10, createdAt = Instant.EPOCH.plusSeconds(5))
    val urgent         = rule(ruleConditions, priority = 1, active = false)
    val generic        = rule(ruleConditions, priority = 50)
    assertEquals(
      BankRules
        .firstMatch(List(generic, newer, urgent, older), transaction("UBER TRIP", -2_300))
        .map(_.id),
      Some(older.id)
    )
    assertEquals(BankRules.firstMatch(List(generic), transaction("LYFT", -2_300)), None)
  }

}
