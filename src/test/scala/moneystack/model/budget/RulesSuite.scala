package moneystack.model.budget

import java.time.Instant
import java.util.UUID

import zio.json.*

import moneystack.model.text.Title
import Fixtures.*

class RulesSuite extends munit.FunSuite {

  private val checking = wallet()
  private val coffee   = category("Coffee")
  private val tagId    = TagId.assume(UUID.randomUUID())

  private def rule(
      conds: List[Condition],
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
      conds,
      actions,
      0L,
      Instant.EPOCH
    )

  private val starbucks = rule(
    List(
      Condition.Text(TextField.Title, TextOp.ContainsAny, List("starbucks", "costa")),
      Condition.Amount(AmountOp.Lte, None, Some(2000))
    ),
    List(
      Action.SetCategory(coffee.id),
      Action.AddTags(List(tagId)),
      Action.SetNote(NoteMode.Append, "#coffee")
    )
  )

  test("all conditions must hold; actions set category, add tags and append notes") {
    val purchase    = transaction(checking, TxKind.Expense, 450, date(3, 2), title = "STARBUCKS #123")
    val (out, hits) = Rules.run(List(starbucks), purchase)
    assertEquals(out.categoryId, Some(coffee.id))
    assertEquals(out.categorySource, CategorySource.Rule)
    assertEquals(out.tags, List(tagId))
    assertEquals(out.note.map(n => n: String), Some("#coffee"))
    assertEquals(hits, List(starbucks.id))
    assertEquals(Rules.run(List(starbucks), purchase.copy(amountMinor = 5000))._2, Nil)
  }

  test("a hand-picked category is never overwritten") {
    val manual =
      transaction(
        checking,
        TxKind.Expense,
        450,
        date(3, 2),
        category = Some(category("Treats")),
        title = "Costa"
      )
    val out = Rules.applyTo(starbucks, manual)
    assertEquals(out.categoryId, manual.categoryId)
    assertEquals(out.tags, List(tagId)) // other actions still apply
  }

  test("any-of rules, list and day conditions, and disabled rules") {
    val created = rule(
      List(Condition.Wallet(in = false, List(checking.id)), Condition.DayOfMonth(1, 5)),
      List(Action.AddTags(List(tagId))),
      all = false
    )
    assert(Rules.matches(created, transaction(checking, TxKind.Expense, 1, date(3, 3))))
    assert(!Rules.matches(created, transaction(checking, TxKind.Expense, 1, date(3, 20))))
    assert(
      !Rules.matches(
        created.copy(enabled = false),
        transaction(checking, TxKind.Expense, 1, date(3, 3))
      )
    )
    assert(
      Rules.matches(
        rule(List(Condition.Text(TextField.Note, TextOp.IsEmpty, Nil)), List(Action.AddTags(Nil))),
        transaction(checking, TxKind.Income, 1, date(3, 3))
      )
    )
  }

  test("validation") {
    assert(Rules.validate(Nil, List(Action.AddTags(Nil))).isLeft)
    assert(Rules.validate(List(Condition.Kind(TxKind.Income)), Nil).isLeft)
    assert(
      Rules
        .validate(
          List(Condition.Amount(AmountOp.Between, Some(10), Some(5))),
          List(Action.AddTags(Nil))
        )
        .isLeft
    )
    assert(
      Rules
        .validate(
          List(Condition.Text(TextField.Title, TextOp.ContainsAny, List(" "))),
          List(Action.AddTags(Nil))
        )
        .isLeft
    )
    assert(Rules.validate(starbucks.conditions, starbucks.actions).isRight)
  }

  test("conditions and actions round-trip through JSON") {
    import RuleJson.given
    val conds = starbucks.conditions ++ List(
      Condition.Payee(in = true, List(PayeeId.assume(UUID.randomUUID()))),
      Condition.Kind(TxKind.Expense),
      Condition.Wallet(in = false, List(checking.id)),
      Condition.DayOfMonth(1, 15)
    )
    assertEquals(conds.toJson.fromJson[List[Condition]], Right(conds))
    assertEquals(starbucks.actions.toJson.fromJson[List[Action]], Right(starbucks.actions))
    assert("""[{"field":"colour"}]""".fromJson[List[Condition]].isLeft)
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
