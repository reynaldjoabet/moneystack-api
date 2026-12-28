package moneystack.model.accounting

import java.time.{Instant, LocalDate}
import java.util.UUID

import moneystack.model.text.Title

// ---------- Bank feed ----------

enum BankTransactionStatus(val key: String) derives CanEqual {

  case Uncategorized extends BankTransactionStatus("uncategorized")
  case Categorized   extends BankTransactionStatus("categorized")
  case Excluded      extends BankTransactionStatus("excluded")

}

object BankTransactionStatus {

  def parse(s: String): Either[String, BankTransactionStatus] =
    values.find(_.key == s.toLowerCase).toRight(s"unknown bank transaction status: $s")

  def render(s: BankTransactionStatus): String = s.key

}

/**
  * A line from a bank feed, in the bank account's currency. Positive amounts are deposits, negative
  * withdrawals. Categorising posts a journal entry against `categoryAccountId`; `postingId` is that
  * posting's source id.
  */
final case class BankTransaction(
    id: BankTransactionId,
    accountId: LedgerAccountId,
    date: LocalDate,
    description: Title,
    amountMinor: Long,
    externalId: Option[String],
    status: BankTransactionStatus,
    ruleId: Option[BankRuleId],
    categoryAccountId: Option[LedgerAccountId],
    contactId: Option[ContactId],
    entryId: Option[JournalEntryId],
    postingId: Option[UUID],
    createdAt: Instant
) {
  def isDeposit: Boolean = amountMinor > 0L
}

// ---------- Rules ----------

enum BankRuleApplyTo(val key: String) derives CanEqual {

  case Deposits    extends BankRuleApplyTo("deposits")
  case Withdrawals extends BankRuleApplyTo("withdrawals")
  case Both        extends BankRuleApplyTo("both")

}

object BankRuleApplyTo {

  def parse(s: String): Either[String, BankRuleApplyTo] =
    values.find(_.key == s.toLowerCase).toRight(s"unknown rule target: $s")

  def render(a: BankRuleApplyTo): String = a.key

}

enum Conjunction(val key: String) derives CanEqual {

  case All extends Conjunction("all")
  case Any extends Conjunction("any")

}

object Conjunction {

  def parse(s: String): Either[String, Conjunction] =
    values.find(_.key == s.toLowerCase).toRight(s"unknown conjunction: $s")

  def render(c: Conjunction): String = c.key

}

enum BankRuleField(val key: String) derives CanEqual {

  case Description extends BankRuleField("description")
  case Amount      extends BankRuleField("amount")

}

object BankRuleField {

  def parse(s: String): Either[String, BankRuleField] =
    values.find(_.key == s.toLowerCase).toRight(s"unknown rule field: $s")

  def render(f: BankRuleField): String = f.key

}

enum BankRuleOperator(val key: String) derives CanEqual {

  case Contains    extends BankRuleOperator("contains")
  case Equals      extends BankRuleOperator("equals")
  case StartsWith  extends BankRuleOperator("starts_with")
  case EndsWith    extends BankRuleOperator("ends_with")
  case GreaterThan extends BankRuleOperator("greater_than")
  case LessThan    extends BankRuleOperator("less_than")

}

object BankRuleOperator {

  def parse(s: String): Either[String, BankRuleOperator] =
    values.find(_.key == s.toLowerCase).toRight(s"unknown rule operator: $s")

  def render(o: BankRuleOperator): String = o.key

}

/**
  * Description tests are case-insensitive; amount tests compare the absolute amount in minor units.
  */
final case class BankRuleCondition(field: BankRuleField, operator: BankRuleOperator, value: String)

/**
  * Lower `priority` runs first. A matching rule tags the transaction; with `autoCategorize` it also
  * posts it to `accountId`.
  */
final case class BankRule(
    id: BankRuleId,
    name: Title,
    priority: Int,
    applyTo: BankRuleApplyTo,
    conjunction: Conjunction,
    conditions: List[BankRuleCondition],
    accountId: LedgerAccountId,
    contactId: Option[ContactId],
    autoCategorize: Boolean,
    active: Boolean,
    createdAt: Instant
)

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
        val text  = bankTransaction.description.toLowerCase
        val value = bankRuleCondition.value.toLowerCase
        bankRuleCondition.operator match {
          case BankRuleOperator.Contains   => text.contains(value)
          case BankRuleOperator.Equals     => text == value
          case BankRuleOperator.StartsWith => text.startsWith(value)
          case BankRuleOperator.EndsWith   => text.endsWith(value)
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
