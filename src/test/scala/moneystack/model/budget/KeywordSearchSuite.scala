package moneystack.model.budget

import java.time.Instant
import java.util.UUID

import scala.util.Random

import moneystack.model.{FreeText, Title}
import Fixtures.*

class KeywordSearchSuite extends munit.FunSuite {

  import KeywordSearchSuite.*

  test("finds what String.contains finds, and the longest keyword") {
    val random = Random(1)
    (1 to 20000).foreach { _ =>
      val keywords      = List.fill(random.nextInt(6))(word(random, 5))
      val text          = word(random, 20)
      val there         = keywords.zipWithIndex.filter((k, _) => k.nonEmpty && text.contains(k))
      val keywordSearch = KeywordSearch(keywords)
      assertEquals(keywordSearch.isIn(text), there.nonEmpty, s"$keywords in '$text'")
      assertEquals(
        keywordSearch.longestIn(text),
        there.maxByOption((k, _) => k.length).map((_, index) => index),
        s"$keywords in '$text'"
      )
    }
  }

  // These take less than half a second. With String.contains for each keyword it was 8 seconds or more

  test("a rule with the most keywords over long notes takes no processor away") {
    val noted =
      transaction(budgetAccount(), TransactionKind.Expense, 1, date(1, 1)).copy(note = note)
    val took = seconds {
      val holds = Rules.matcher(rule(1))
      assert(!(1 to 500).exists(_ => holds(noted)))
    }
    assert(took < 4, s"$took s")
  }

  test("nor do many payees for a long file") {
    val random = Random(1)
    val payees = (1 to 5).map { n =>
      val aliases = List.fill(500)(
        List.fill(40)(('a' + random.nextInt(26)).toChar.toString * 4).mkString(" ")
      )
      Payee(PayeeId.assume(UUID.randomUUID()), owner, Title.assume(s"P$n"), aliases, None)
    }.toList
    val took = seconds {
      val find = Payees.finder(payees)
      (1 to 2000).foreach(n => assertEquals(find(s"shop $n"), None))
    }
    assert(took < 4, s"$took s")
  }

}

object KeywordSearchSuite {

  // Few letters, so that keywords overlap each other and are often found
  private def word(random: Random, longest: Int): String =
    List.fill(random.nextInt(longest + 1))("ab ".charAt(random.nextInt(3))).mkString

  private val note = Some(FreeText.assume("a" * 8000))

  private def rule(number: Int): Rule = {
    val keywords = (0 until Rules.MaxKeywords)
      .map(n => s"${"a" * 31}${('b' + (n + number) % 25).toChar}${"a" * 32}")
      .toList
    Rule(
      RuleId.assume(UUID.randomUUID()),
      owner,
      Title("R"),
      number,
      enabled = true,
      matchAll = false,
      List.fill(Rules.MaxConditions)(
        RuleCondition.Text(TextField.Note, TextOperator.ContainsAny, keywords)
      ),
      List(Action.ExcludeFromStats),
      0L,
      Instant.EPOCH
    )
  }

  private def seconds(work: => Unit): Double = {
    val start = System.nanoTime
    work
    (System.nanoTime - start) / 1e9
  }

}
