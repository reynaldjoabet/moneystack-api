package moneystack.model.budget

import moneystack.model.error.BudgetError

/**
  * What refers to one category, payee, tag or account, made to refer to another. These are the
  * places that the database can't follow by itself: rules and the trash hold ids in JSON.
  */
object Merges {

  private def replaced[A](ids: List[A], from: A, into: A)(using CanEqual[A, A]): List[A] =
    if (ids.contains(from)) ids.map(id => if (id == from) into else id).distinct else ids

  private def withActions(rule: Rule)(change: Action => Action): Rule =
    rule.copy(actions = rule.actions.map(change))

  private def withConditions(rule: Rule)(change: RuleCondition => RuleCondition): Rule =
    rule.copy(conditions = rule.conditions.map(change))

  // ---- categories ----

  def categoryInRule(from: CategoryId, into: CategoryId)(rule: Rule): Rule = withActions(rule) {
    case Action.SetCategory(categoryId) if categoryId == from => Action.SetCategory(into)
    case other                                                => other
  }

  def categoryInTransaction(from: CategoryId, into: CategoryId)(
      transaction: Transaction
  ): Transaction = {
    def moved(categoryId: CategoryId) = if (categoryId == from) into else categoryId
    transaction.copy(
      categoryId = transaction.categoryId.map(moved),
      splits = transaction.splits.map(split => split.copy(categoryId = moved(split.categoryId)))
    )
  }

  /**
    * `into` with everything below `from`. Categories have one level of nesting, which must stay so.
    */
  def categoriesFit(
      from: Category,
      into: Category,
      hasChildren: Boolean
  ): Either[BudgetError, Unit] = {
    def need(ok: Boolean, reason: String) = Either.cond(ok, (), BudgetError.Invalid(reason))
    for {
      _ <- need(from.kind == into.kind, "an income and an expense category can't be merged")
      _ <- need(!into.archived, s"category ${into.name} is archived")
      _ <- need(
             !into.parentId.contains(from.id),
             "a category can't be merged into one of its own subcategories"
           )
      _ <- need(
             !hasChildren || into.parentId.isEmpty,
             "a category with subcategories can only be merged into a top-level one"
           )
    } yield ()
  }

  // ---- payees ----

  def payeeInRule(from: PayeeId, into: PayeeId)(rule: Rule): Rule =
    withActions(
      withConditions(rule) {
        case RuleCondition.Payee(in, payeeIds) =>
          RuleCondition.Payee(in, replaced(payeeIds, from, into))
        case other => other
      }
    ) {
      case Action.SetPayee(payeeId) if payeeId == from => Action.SetPayee(into)
      case other                                       => other
    }

  def payeeInTransaction(from: PayeeId, into: PayeeId)(transaction: Transaction): Transaction =
    transaction.copy(payeeId = transaction.payeeId.map(id => if (id == from) into else id))

  /**
    * `into`, recognised by the name and aliases of `from` as well, so that the next import finds
    * it. Its own default category wins.
    */
  def payee(from: Payee, into: Payee): Payee = into.copy(
    aliases = (into.aliases ++ ((from.name: String) :: from.aliases)).distinct
      .filter(_ != (into.name: String)),
    defaultCategoryId = into.defaultCategoryId.orElse(from.defaultCategoryId)
  )

  // ---- tags ----

  def tagInRule(from: TagId, into: TagId)(rule: Rule): Rule = withActions(rule) {
    case Action.AddTags(tagIds) => Action.AddTags(replaced(tagIds, from, into))
    case other                  => other
  }

  def tagInTransaction(from: TagId, into: TagId)(transaction: Transaction): Transaction =
    transaction.copy(
      tags = replaced(transaction.tags, from, into),
      splits = transaction.splits.map(split => split.copy(tags = replaced(split.tags, from, into)))
    )

  // ---- accounts ----

  def budgetAccountInRule(from: BudgetAccountId, into: BudgetAccountId)(rule: Rule): Rule =
    withConditions(rule) {
      case RuleCondition.BudgetAccount(in, budgetAccountIds) =>
        RuleCondition.BudgetAccount(in, replaced(budgetAccountIds, from, into))
      case other => other
    }

  /**
    * `None` for a transfer between the two, which would go from an account to itself.
    */
  def budgetAccountInTransaction(from: BudgetAccountId, into: BudgetAccountId)(
      transaction: Transaction
  ): Option[Transaction] = {
    def moved(budgetAccountId: BudgetAccountId) =
      if (budgetAccountId == from) into else budgetAccountId
    val movedTransaction = transaction.copy(
      budgetAccountId = moved(transaction.budgetAccountId),
      toBudgetAccountId = transaction.toBudgetAccountId.map(moved)
    )
    Option.when(!movedTransaction.toBudgetAccountId.contains(movedTransaction.budgetAccountId))(
      movedTransaction
    )
  }

}
