package moneystack.model.accounting

import moneystack.model.error.LedgerError

object BankRules {

  def validate(bankRuleConditions: List[BankRuleCondition]): Either[LedgerError, Unit] = {
    def check(bankRuleCondition: BankRuleCondition): Option[String] =
      (bankRuleCondition.field, bankRuleCondition.operator) match {
        case (_, _) if bankRuleCondition.value.trim.isEmpty =>
          Some("condition value must not be blank")
        case (
              BankRuleField.Amount,
              BankRuleOperator.Equals | BankRuleOperator.GreaterThan | BankRuleOperator.LessThan
            ) =>
          bankRuleCondition.value.toLongOption
            .filter(_ >= 0L)
            .fold(
              Some(
                s"amount must be a non-negative integer of minor units: ${bankRuleCondition.value}"
              )
            )(_ => None)
        case (BankRuleField.Amount, op) => Some(s"${op.key} does not apply to amounts")
        case (
              BankRuleField.Description,
              BankRuleOperator.GreaterThan | BankRuleOperator.LessThan
            ) =>
          Some(s"${bankRuleCondition.operator.key} does not apply to descriptions")
        case (BankRuleField.Description, _) => None
      }
    if (bankRuleConditions.isEmpty)
      Left(LedgerError.InvalidRule("a rule needs at least one condition"))
    else
      bankRuleConditions.iterator
        .map(check)
        .collectFirst { case Some(message) => LedgerError.InvalidRule(message) }
        .toLeft(())
  }

  def matches(bankRule: BankRule, bankTransaction: BankTransaction): Boolean = {
    val direction = bankRule.applyTo match {
      case BankRuleApplyTo.Deposits    => bankTransaction.isDeposit
      case BankRuleApplyTo.Withdrawals => !bankTransaction.isDeposit
      case BankRuleApplyTo.Both        => true
    }
    val results = bankRule.conditions.map(holds(_, bankTransaction))
    direction &&
    (bankRule.conjunction match {
      case Conjunction.All => results.forall(identity)
      case Conjunction.Any => results.exists(identity)
    })
  }

  /**
    * The first active rule, by priority then age, that matches `bankTransaction`.
    */
  def firstMatch(bankRules: List[BankRule], bankTransaction: BankTransaction): Option[BankRule] =
    bankRules
      .filter(_.active)
      .sortBy(r => (r.priority, r.createdAt))
      .find(matches(_, bankTransaction))

  private def holds(
      bankRuleCondition: BankRuleCondition,
      bankTransaction: BankTransaction
  ): Boolean =
    bankRuleCondition.field match {
      case BankRuleField.Description =>
        val text         = bankTransaction.description.toLowerCase
        val expectedText = bankRuleCondition.value.toLowerCase
        bankRuleCondition.operator match {
          case BankRuleOperator.Contains   => text.contains(expectedText)
          case BankRuleOperator.Equals     => text == expectedText
          case BankRuleOperator.StartsWith => text.startsWith(expectedText)
          case BankRuleOperator.EndsWith   => text.endsWith(expectedText)
          case _                           => false
        }
      case BankRuleField.Amount =>
        val amount = math.abs(bankTransaction.amountMinor)
        bankRuleCondition.value.toLongOption.exists { v =>
          bankRuleCondition.operator match {
            case BankRuleOperator.Equals      => amount == v
            case BankRuleOperator.GreaterThan => amount > v
            case BankRuleOperator.LessThan    => amount < v
            case _                            => false
          }
        }
    }

}
