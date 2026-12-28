package moneystack.model.budget

import java.time.Instant

import moneystack.model.text.{FreeText, Title}
import resourceserver.model.jose.Subject

// ---------- Automation rules ----------

enum TextField(val key: String) derives CanEqual {

  case Title extends TextField("title")
  case Note  extends TextField("note")

}

object TextField extends Keyed[TextField] { def key(a: TextField) = a.key }

enum TextOp(val key: String) derives CanEqual {

  case ContainsAny    extends TextOp("contains_any")
  case NotContainsAny extends TextOp("not_contains_any")
  case StartsWithAny  extends TextOp("starts_with_any")
  case EndsWithAny    extends TextOp("ends_with_any")
  case EqualsAny      extends TextOp("equals_any")
  case IsEmpty        extends TextOp("is_empty")

}

object TextOp extends Keyed[TextOp] { def key(a: TextOp) = a.key }

enum AmountOp(val key: String) derives CanEqual {

  case Gte     extends AmountOp("gte")
  case Lte     extends AmountOp("lte")
  case Between extends AmountOp("between")
  case Equals  extends AmountOp("equals")

}

object AmountOp extends Keyed[AmountOp] { def key(a: AmountOp) = a.key }

enum NoteMode(val key: String) derives CanEqual {

  case Replace extends NoteMode("replace")
  case Append  extends NoteMode("append")
  case Prepend extends NoteMode("prepend")

}

object NoteMode extends Keyed[NoteMode] { def key(a: NoteMode) = a.key }

/**
  * Text tests are case-insensitive; amounts are minor units of the transaction's currency.
  */
enum Condition derives CanEqual {

  case Text(field: TextField, op: TextOp, values: List[String])
  case Payee(in: Boolean, ids: List[PayeeId])
  case Amount(op: AmountOp, min: Option[Long], max: Option[Long])
  case Kind(kind: TxKind)
  case Wallet(in: Boolean, ids: List[WalletId])
  case DayOfMonth(min: Int, max: Int)

}

enum Action derives CanEqual {

  case SetCategory(categoryId: CategoryId)
  case AddTags(tagIds: List[TagId])
  case SetPayee(payeeId: PayeeId)
  case SetNote(mode: NoteMode, value: String)

  /**
    * Leaves the transaction out of reports and budgets, unless its author chose otherwise.
    */
  case ExcludeFromStats

}

/**
  * Rules run in `position` order; with `matchAll` every condition must hold, otherwise any.
  */
final case class Rule(
    id: RuleId,
    ownerId: Subject,
    name: Title,
    position: Int,
    enabled: Boolean,
    matchAll: Boolean,
    conditions: List[Condition],
    actions: List[Action],
    matchCount: Long,
    createdAt: Instant
)

object Rules {

  val MaxConditions = 10
  val MaxActions    = 4
  val MaxKeywords   = 20

  private val SearchesText = Set(TextOp.ContainsAny, TextOp.NotContainsAny)

  def validate(conditions: List[Condition], actions: List[Action]): Either[BudgetError, Unit] = {
    def bad(msg: String) = Left(BudgetError.Invalid(msg))
    val conditionErrors  = conditions.collectFirst {
      case Condition.Text(_, textOp, vs)
          if textOp != TextOp.IsEmpty && (vs.isEmpty || vs.exists(_.trim.isEmpty)) =>
        "text conditions need non-blank keywords"
      case Condition.Text(_, _, vs) if vs.size > MaxKeywords || vs.exists(_.length > 64) =>
        s"at most $MaxKeywords keywords of 64 characters"
      case Condition.Amount(AmountOp.Between, min, max)
          if min.isEmpty || max.isEmpty || min.exists(m => max.exists(m > _)) =>
        "between needs min <= max"
      case Condition.Amount(AmountOp.Gte | AmountOp.Equals, None, _)          => "gte and equals need min"
      case Condition.Amount(AmountOp.Lte, _, None)                            => "lte needs max"
      case Condition.DayOfMonth(min, max) if min < 1 || max > 31 || min > max =>
        "day of month must be within 1-31, min <= max"
      case Condition.Payee(_, ids) if ids.isEmpty  => "payee conditions need ids"
      case Condition.Wallet(_, ids) if ids.isEmpty => "wallet conditions need ids"
    }
    if (conditions.isEmpty) bad("a rule needs at least one condition")
    else if (conditions.size > MaxConditions) bad(s"at most $MaxConditions conditions")
    else if (actions.isEmpty || actions.size > MaxActions)
      bad(s"a rule needs 1 to $MaxActions actions")
    else if (
      actions.exists {
        case Action.AddTags(ids) => ids.sizeIs > Tag.MaxPerItem
        case _                   => false
      }
    )
      bad(s"a rule adds at most ${Tag.MaxPerItem} tags")
    else if (actions.count(_ == Action.ExcludeFromStats) > 1)
      bad("exclude_from_stats is given more than once")
    else conditionErrors.fold(Right(()))(bad)
  }

  def matches(rule: Rule, transaction: Transaction): Boolean = matcher(rule)(transaction)

  /**
    * As [[matches]], for many transactions: the keywords are prepared only once.
    */
  def matcher(rule: Rule): Transaction => Boolean =
    if (!rule.enabled) _ => false
    else {
      val conditions = rule.conditions.map(prepared)
      if (rule.matchAll) tx => conditions.forall(_(tx)) else tx => conditions.exists(_(tx))
    }

  private def prepared(condition: Condition): Transaction => Boolean = condition match {
    case Condition.Text(textField, textOp, values) if SearchesText(textOp) =>
      val keywordSearch = KeywordSearch(values.map(_.toLowerCase))
      tx => keywordSearch.isIn(textOf(textField, tx)) == (textOp == TextOp.ContainsAny)
    case other => holds(other, _)
  }

  private def textOf(textField: TextField, transaction: Transaction): String = (textField match {
    case TextField.Title => transaction.title: String
    case TextField.Note  => transaction.note.getOrElse("")
  }).toLowerCase

  private def holds(condition: Condition, transaction: Transaction): Boolean = condition match {
    case Condition.Text(textField, textOp, values) =>
      val text   = textOf(textField, transaction)
      val wanted = values.map(_.toLowerCase)
      textOp match {
        case TextOp.ContainsAny    => KeywordSearch(wanted).isIn(text)
        case TextOp.NotContainsAny => !KeywordSearch(wanted).isIn(text)
        case TextOp.StartsWithAny  => wanted.exists(text.startsWith)
        case TextOp.EndsWithAny    => wanted.exists(text.endsWith)
        case TextOp.EqualsAny      => wanted.contains(text)
        case TextOp.IsEmpty        => text.trim.isEmpty
      }
    case Condition.Payee(in, ids)             => transaction.payeeId.exists(ids.contains) == in
    case Condition.Amount(amountOp, min, max) =>
      val amount = transaction.amountMinor
      amountOp match {
        case AmountOp.Gte     => min.exists(amount >= _)
        case AmountOp.Lte     => max.exists(amount <= _)
        case AmountOp.Between => min.exists(amount >= _) && max.exists(amount <= _)
        case AmountOp.Equals  => min.contains(amount)
      }
    case Condition.Kind(k)            => transaction.kind == k
    case Condition.Wallet(in, ids)    => ids.contains(transaction.walletId) == in
    case Condition.DayOfMonth(lo, hi) =>
      transaction.date.getDayOfMonth >= lo && transaction.date.getDayOfMonth <= hi
  }

  /**
    * Applies `rule`'s actions. A category chosen by hand (or by its schedule) is never overwritten;
    * tags are added, not replaced.
    */
  def applyTo(rule: Rule, transaction: Transaction): Transaction =
    rule.actions.foldLeft(transaction) { (t, action) =>
      action match {
        case Action.SetCategory(categoryId) =>
          if (
            t.categorySource == CategorySource.Manual || t.categorySource == CategorySource.Schedule || t.kind == TxKind.Transfer ||
            t.splits.nonEmpty
          ) t
          else t.copy(categoryId = Some(categoryId), categorySource = CategorySource.Rule)
        case Action.AddTags(ids)         => t.copy(tags = Tag.added(t.tags, ids))
        case Action.SetPayee(id)         => t.copy(payeeId = Some(id))
        case Action.SetNote(noteMode, v) =>
          val current = t.note.getOrElse("")
          val next    = noteMode match {
            case NoteMode.Replace => v
            case NoteMode.Append  => if (current.isEmpty) v else s"$current $v"
            case NoteMode.Prepend => if (current.isEmpty) v else s"$v $current"
          }
          t.copy(note = FreeText.option(next.take(8000)))
        case Action.ExcludeFromStats => t.copy(excludeFromStats = true)
      }
    }

  /**
    * `rules` without the actions that would put a transaction in an archived category.
    */
  def usable(rules: List[Rule], categories: List[Category]): List[Rule] = {
    val archived = categories.filter(_.archived).map(_.id).toSet
    rules.map(r =>
      r.copy(actions = r.actions.filter {
        case Action.SetCategory(id) => !archived(id)
        case _                      => true
      })
    )
  }

  /**
    * Runs every matching rule in order; returns the result and the rules that matched.
    */
  def run(rules: List[Rule], transaction: Transaction): (Transaction, List[RuleId]) =
    rules.sortBy(_.position).foldLeft((transaction, List.empty[RuleId])) { case ((t, hit), r) =>
      if (matches(r, t)) (applyTo(r, t), hit :+ r.id) else (t, hit)
    }

  /**
    * As [[run]], for many transactions. One rule after the other for all of them, so that only the
    * keywords of one rule are in memory at a time.
    */
  def runAll(rules: List[Rule], transactions: List[Transaction]): List[Transaction] =
    rules.sortBy(_.position).foldLeft(transactions) { (allTransactions, rule) =>
      val holds = matcher(rule)
      allTransactions.map(tx => if (holds(tx)) applyTo(rule, tx) else tx)
    }

}

// ---------- Payees ----------

object Payees {

  /**
    * Lower-case letters only, single-spaced: "AMZN Mktp US*2K4" and "amzn mktp us" compare equal.
    */
  def normalize(s: String): String =
    s.toLowerCase
      .map(c => if (c.isLetter) c else ' ')
      .split("\\s+")
      .filter(_.nonEmpty)
      .mkString(" ")

  /**
    * The payee for a transaction title: an exact match on name or alias wins, then the longest name
    * or alias contained in the title.
    */
  def find(payees: List[Payee], title: String): Option[Payee] = finder(payees)(title)

  /**
    * As [[find]], for many titles: the names and aliases are prepared only once.
    */
  def finder(payees: List[Payee]): String => Option[Payee] = {
    val named   = payees.flatMap(p => (p.name :: p.aliases).map(normalize(_) -> p)).toVector
    val exact   = named.reverseIterator.toMap // the first of several with the same name
    val phrases = named.filter(_._1.nonEmpty)
    // With the spaces, only whole words match
    val keywordSearch = KeywordSearch(phrases.map((name, _) => s" $name "))
    title => {
      val text = normalize(title)
      exact.get(text).orElse(keywordSearch.longestIn(s" $text ").map(phrases(_)._2))
    }
  }

}
