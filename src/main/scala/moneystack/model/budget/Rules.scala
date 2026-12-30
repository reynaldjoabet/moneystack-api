package moneystack.model.budget

import moneystack.model.error.BudgetError
import moneystack.model.FreeText

object Rules {

  val MaxConditions = 10
  val MaxActions    = 4
  val MaxKeywords   = 20

  private val SearchesText = Set(TextOperator.ContainsAny, TextOperator.NotContainsAny)

  def validate(
      conditions: List[RuleCondition],
      actions: List[Action]
  ): Either[BudgetError, Unit] = {
    def bad(message: String) = Left(BudgetError.Invalid(message))
    val conditionErrors      = conditions.collectFirst {
      case RuleCondition.Text(_, textOperator, vs)
          if textOperator != TextOperator.IsEmpty && (vs.isEmpty || vs.exists(_.trim.isEmpty)) =>
        "text conditions need non-blank keywords"
      case RuleCondition.Text(_, _, vs) if vs.size > MaxKeywords || vs.exists(_.length > 64) =>
        s"at most $MaxKeywords keywords of 64 characters"
      case RuleCondition.Amount(AmountOperator.Between, min, max)
          if min.isEmpty || max.isEmpty || min.exists(m => max.exists(m > _)) =>
        "between needs min <= max"
      case RuleCondition.Amount(AmountOperator.Gte | AmountOperator.Equals, None, _) =>
        "gte and equals need min"
      case RuleCondition.Amount(AmountOperator.Lte, _, None)                      => "lte needs max"
      case RuleCondition.DayOfMonth(min, max) if min < 1 || max > 31 || min > max =>
        "day of month must be within 1-31, min <= max"
      case RuleCondition.Payee(_, ids) if ids.isEmpty         => "payee conditions need ids"
      case RuleCondition.BudgetAccount(_, ids) if ids.isEmpty => "account conditions need ids"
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

  private def prepared(ruleCondition: RuleCondition): Transaction => Boolean = ruleCondition match {
    case RuleCondition.Text(textField, textOperator, values) if SearchesText(textOperator) =>
      val keywordSearch = KeywordSearch(values.map(_.toLowerCase))
      tx => keywordSearch.isIn(textOf(textField, tx)) == (textOperator == TextOperator.ContainsAny)
    case other => holds(other, _)
  }

  private def textOf(textField: TextField, transaction: Transaction): String = (textField match {
    case TextField.Title => transaction.title: String
    case TextField.Note  => transaction.note.getOrElse("")
  }).toLowerCase

  private def holds(ruleCondition: RuleCondition, transaction: Transaction): Boolean =
    ruleCondition match {
      case RuleCondition.Text(textField, textOperator, values) =>
        val text   = textOf(textField, transaction)
        val wanted = values.map(_.toLowerCase)
        textOperator match {
          case TextOperator.ContainsAny    => KeywordSearch(wanted).isIn(text)
          case TextOperator.NotContainsAny => !KeywordSearch(wanted).isIn(text)
          case TextOperator.StartsWithAny  => wanted.exists(text.startsWith)
          case TextOperator.EndsWithAny    => wanted.exists(text.endsWith)
          case TextOperator.EqualsAny      => wanted.contains(text)
          case TextOperator.IsEmpty        => text.trim.isEmpty
        }
      case RuleCondition.Payee(in, ids)                   => transaction.payeeId.exists(ids.contains) == in
      case RuleCondition.Amount(amountOperator, min, max) =>
        val amount = transaction.amountMinor
        amountOperator match {
          case AmountOperator.Gte     => min.exists(amount >= _)
          case AmountOperator.Lte     => max.exists(amount <= _)
          case AmountOperator.Between => min.exists(amount >= _) && max.exists(amount <= _)
          case AmountOperator.Equals  => min.contains(amount)
        }
      case RuleCondition.Kind(k)                => transaction.kind == k
      case RuleCondition.BudgetAccount(in, ids) => ids.contains(transaction.budgetAccountId) == in
      case RuleCondition.DayOfMonth(lo, hi)     =>
        transaction.date.getDayOfMonth >= lo && transaction.date.getDayOfMonth <= hi
    }

  /**
    * Applies `rule`'s actions. A category chosen by hand (or by its recurring transaction) is never
    * overwritten; tags are added, not replaced.
    */
  def applyTo(rule: Rule, transaction: Transaction): Transaction =
    rule.actions.foldLeft(transaction) { (t, action) =>
      action match {
        case Action.SetCategory(categoryId) =>
          if (
            t.categorySource == CategorySource.Manual || t.categorySource == CategorySource.Recurring || t.kind == TransactionKind.Transfer ||
            t.splits.nonEmpty
          ) t
          else t.copy(categoryId = Some(categoryId), categorySource = CategorySource.Rule)
        case Action.AddTags(ids)         => t.copy(tags = Tag.added(t.tags, ids))
        case Action.SetPayee(id)         => t.copy(payeeId = Some(id))
        case Action.SetNote(noteMode, v) =>
          val existingNote = t.note.getOrElse("")
          val next         = noteMode match {
            case NoteMode.Replace => v
            case NoteMode.Append  => if (existingNote.isEmpty) v else s"$existingNote $v"
            case NoteMode.Prepend => if (existingNote.isEmpty) v else s"$v $existingNote"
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
  def run(
      rules: List[Rule],
      transaction: Transaction
  ): (updatedTransaction: Transaction, matchedRuleIds: List[RuleId]) =
    rules.sortBy(_.position).foldLeft((transaction, List.empty[RuleId])) {
      case ((currentTransaction, matchedRuleIds), rule) =>
        if (matches(rule, currentTransaction))
          (applyTo(rule, currentTransaction), matchedRuleIds :+ rule.id)
        else (currentTransaction, matchedRuleIds)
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
