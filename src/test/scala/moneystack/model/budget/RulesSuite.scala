package moneystack.model.budget

import java.time.Instant
import java.util.UUID

import zio.json.*

import moneystack.model.Title
import Fixtures.*

class RulesSuite extends munit.FunSuite {

  private val checking = budgetAccount()
  private val coffee   = category("Coffee")
  private val tagId    = TagId.assume(UUID.randomUUID())

  private def rule(
      conditions: List[RuleCondition],
      actions: List[Action],
      all: Boolean = true,
      position: Int = 1
  ) =
    Rule(
      RuleId.assume(UUID.randomUUID()),
      owner,
      Title("r"),
      position,
      enabled = true,
      all,
      conditions,
      actions,
      0L,
      Instant.EPOCH
    )

  private val starbucks = rule(
    List(
      RuleCondition.Text(TextField.Title, TextOperator.ContainsAny, List("starbucks", "costa")),
      RuleCondition.Amount(AmountOperator.Lte, None, Some(2000))
    ),
    List(
      Action.SetCategory(coffee.id),
      Action.AddTags(List(tagId)),
      Action.SetNote(NoteMode.Append, "#coffee")
    )
  )

  test("all conditions must hold; actions set category, add tags and append notes") {
    val purchaseTransaction =
      transaction(checking, TransactionKind.Expense, 450, date(3, 2), title = "STARBUCKS #123")
    val (changedTransaction, hits) = Rules.run(List(starbucks), purchaseTransaction)
    assertEquals(changedTransaction.categoryId, Some(coffee.id))
    assertEquals(changedTransaction.categorySource, CategorySource.Rule)
    assertEquals(changedTransaction.tags, List(tagId))
    assertEquals(changedTransaction.note.map(n => n: String), Some("#coffee"))
    assertEquals(hits, List(starbucks.id))
    assertEquals(
      Rules.run(List(starbucks), purchaseTransaction.copy(amountMinor = 5000)).matchedRuleIds,
      Nil
    )
  }

  test("a hand-picked category is never overwritten") {
    val manual =
      transaction(
        checking,
        TransactionKind.Expense,
        450,
        date(3, 2),
        category = Some(category("Treats")),
        title = "Costa"
      )
    val changedTransaction = Rules.applyTo(starbucks, manual)
    assertEquals(changedTransaction.categoryId, manual.categoryId)
    assertEquals(changedTransaction.tags, List(tagId)) // other actions still apply
  }

  test("any-of rules, list and day conditions, and disabled rules") {
    val createdRule = rule(
      List(
        RuleCondition.BudgetAccount(in = false, List(checking.id)),
        RuleCondition.DayOfMonth(1, 5)
      ),
      List(Action.AddTags(List(tagId))),
      all = false
    )
    assert(
      Rules.matches(createdRule, transaction(checking, TransactionKind.Expense, 1, date(3, 3)))
    )
    assert(
      !Rules.matches(createdRule, transaction(checking, TransactionKind.Expense, 1, date(3, 20)))
    )
    assert(
      !Rules.matches(
        createdRule.copy(enabled = false),
        transaction(checking, TransactionKind.Expense, 1, date(3, 3))
      )
    )
    assert(
      Rules.matches(
        rule(
          List(RuleCondition.Text(TextField.Note, TextOperator.IsEmpty, Nil)),
          List(Action.AddTags(Nil))
        ),
        transaction(checking, TransactionKind.Income, 1, date(3, 3))
      )
    )
  }

  test("validation") {
    assert(Rules.validate(Nil, List(Action.AddTags(Nil))).isLeft)
    assert(Rules.validate(List(RuleCondition.Kind(TransactionKind.Income)), Nil).isLeft)
    assert(
      Rules
        .validate(
          List(RuleCondition.Amount(AmountOperator.Between, Some(10), Some(5))),
          List(Action.AddTags(Nil))
        )
        .isLeft
    )
    assert(
      Rules
        .validate(
          List(RuleCondition.Text(TextField.Title, TextOperator.ContainsAny, List(" "))),
          List(Action.AddTags(Nil))
        )
        .isLeft
    )
    assert(Rules.validate(starbucks.conditions, starbucks.actions).isRight)
  }

  test("conditions and actions round-trip through JSON") {
    import RuleJson.given
    val conditions = starbucks.conditions ++ List(
      RuleCondition.Payee(in = true, List(PayeeId.assume(UUID.randomUUID()))),
      RuleCondition.Kind(TransactionKind.Expense),
      RuleCondition.BudgetAccount(in = false, List(checking.id)),
      RuleCondition.DayOfMonth(1, 15)
    )
    import RuleJson.Codecs.given
    import moneystack.model.JsonCodecs
    import com.github.plokhotnyuk.jsoniter_scala.core.{JsonValueCodec, writeToString}
    given conditionsCodec: JsonValueCodec[List[RuleCondition]] =
      JsonCodecs.stored[List[RuleCondition]]
    given actionsCodec: JsonValueCodec[List[Action]] = JsonCodecs.stored[List[Action]]
    assertEquals(JsonCodecs.readStored[List[RuleCondition]](conditions.toJson), Right(conditions))
    assertEquals(writeToString(conditions).fromJson[List[RuleCondition]], Right(conditions))
    assertEquals(
      JsonCodecs.readStored[List[Action]](starbucks.actions.toJson),
      Right(starbucks.actions)
    )
    assertEquals(writeToString(starbucks.actions).fromJson[List[Action]], Right(starbucks.actions))
    assertEquals(conditions.toJson.fromJson[List[RuleCondition]], Right(conditions))
    assertEquals(starbucks.actions.toJson.fromJson[List[Action]], Right(starbucks.actions))
    assert("""[{"field":"colour"}]""".fromJson[List[RuleCondition]].isLeft)
  }

  test("payees match on normalised names and aliases, preferring exact then longest") {
    val amazon =
      Payee(PayeeId.assume(UUID.randomUUID()), owner, Title("Amazon"), List("AMZN Mktp"), None)
    val prime  = Payee(PayeeId.assume(UUID.randomUUID()), owner, Title("Amazon Prime"), Nil, None)
    val payees = List(amazon, prime)
    assertEquals(Payees.find(payees, "AMZN Mktp US*2K4").map(_.id), Some(amazon.id))
    assertEquals(Payees.find(payees, "amazon prime video").map(_.id), Some(prime.id))
    assertEquals(Payees.find(payees, "AMAZON").map(_.id), Some(amazon.id))
    assertEquals(Payees.find(payees, "Amazonia cafe"), None) // whole words only
    assertEquals(Payees.normalize("  Uber *Trip 1234 "), "uber trip")
  }

}
