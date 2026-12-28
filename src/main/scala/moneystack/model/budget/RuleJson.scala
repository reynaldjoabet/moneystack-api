package moneystack.model.budget

import zio.json.*

import io.github.iltotore.iron.zioJson.given
import moneystack.model.EnumCodec

/**
  * JSON for rule conditions and actions, used both on the wire and in the `conditions` and
  * `actions` columns. Conditions are tagged by `field`, actions by `type`.
  */
object RuleJson {

  given JsonCodec[TransactionKind] = EnumCodec(TransactionKind.render, TransactionKind.parse)
  given JsonCodec[TextField]       = EnumCodec(TextField.render, TextField.parse)
  given JsonCodec[TextOperator]    = EnumCodec(TextOperator.render, TextOperator.parse)
  given JsonCodec[AmountOperator]  = EnumCodec(AmountOperator.render, AmountOperator.parse)
  given JsonCodec[NoteMode]        = EnumCodec(NoteMode.render, NoteMode.parse)

  /**
    * The fields of all conditions together. Which ones are there depends on `field`.
    */
  private final case class ConditionFields[Id](
      field: String,
      operator: Option[String] = None,
      values: Option[List[String]] = None,
      ids: Option[List[Id]] = None,
      min: Option[Long] = None,
      max: Option[Long] = None,
      value: Option[TransactionKind] = None
  )

  private final case class Tagged(field: String) derives JsonDecoder

  private def needed[A](name: String, value: Option[A]): Either[String, A] =
    value.toRight(s".$name(missing)")

  private def membership(in: Boolean): String = if (in) "in" else "not_in"

  private def membershipOf(operator: Option[String]): Either[String, Boolean] =
    needed("operator", operator).flatMap {
      case "in"     => Right(true)
      case "not_in" => Right(false)
      case other    => Left(s"unknown operator: $other")
    }

  private def day(name: String, value: Option[Long]): Either[String, Int] =
    needed(name, value).flatMap(number =>
      Either.cond(number.isValidInt, number.toInt, s".$name(not a day of the month)")
    )

  private def conditionOf(
      conditionFields: ConditionFields[PayeeId]
  ): Either[String, RuleCondition] =
    conditionFields.field match {
      case "title" | "note" =>
        for {
          textField    <- TextField.parse(conditionFields.field)
          textOperator <- needed("operator", conditionFields.operator).flatMap(TextOperator.parse)
        } yield RuleCondition.Text(textField, textOperator, conditionFields.values.getOrElse(Nil))
      case "payee" =>
        for {
          in       <- membershipOf(conditionFields.operator)
          payeeIds <- needed("ids", conditionFields.ids)
        } yield RuleCondition.Payee(in, payeeIds)
      case "amount" =>
        needed("operator", conditionFields.operator)
          .flatMap(AmountOperator.parse)
          .map(RuleCondition.Amount(_, conditionFields.min, conditionFields.max))
      case "type"         => needed("value", conditionFields.value).map(RuleCondition.Kind(_))
      case "day_of_month" =>
        for {
          min <- day("min", conditionFields.min)
          max <- day("max", conditionFields.max)
        } yield RuleCondition.DayOfMonth(min, max)
      case other => Left(s"unknown condition field: $other")
    }

  private def budgetAccountCondition(
      conditionFields: ConditionFields[BudgetAccountId]
  ): Either[String, RuleCondition] =
    for {
      in               <- membershipOf(conditionFields.operator)
      budgetAccountIds <- needed("ids", conditionFields.ids)
    } yield RuleCondition.BudgetAccount(in, budgetAccountIds)

  private val payeeFields         = DeriveJsonCodec.gen[ConditionFields[PayeeId]]
  private val budgetAccountFields = DeriveJsonCodec.gen[ConditionFields[BudgetAccountId]]

  given JsonEncoder[RuleCondition] = {
    val otherEncoder = payeeFields.encoder.contramap[RuleCondition] {
      case RuleCondition.Text(textField, textOperator, values) =>
        ConditionFields(
          TextField.render(textField),
          Some(TextOperator.render(textOperator)),
          values = Some(values)
        )
      case RuleCondition.Payee(in, payeeIds) =>
        ConditionFields("payee", Some(membership(in)), ids = Some(payeeIds))
      case RuleCondition.Amount(amountOperator, min, max) =>
        ConditionFields("amount", Some(AmountOperator.render(amountOperator)), min = min, max = max)
      case RuleCondition.Kind(kind)           => ConditionFields("type", Some("equals"), value = Some(kind))
      case RuleCondition.DayOfMonth(min, max) =>
        ConditionFields(
          "day_of_month",
          Some("between"),
          min = Some(min.toLong),
          max = Some(max.toLong)
        )
      // Written below, because its ids are of another type
      case RuleCondition.BudgetAccount(in, _) => ConditionFields("account", Some(membership(in)))
    }
    val budgetAccountEncoder =
      budgetAccountFields.encoder.contramap[RuleCondition.BudgetAccount](budgetAccountCondition =>
        ConditionFields(
          "account",
          Some(membership(budgetAccountCondition.in)),
          ids = Some(budgetAccountCondition.ids)
        )
      )
    new JsonEncoder[RuleCondition] {
      def unsafeEncode(
          ruleCondition: RuleCondition,
          indent: Option[Int],
          out: zio.json.internal.Write
      ): Unit = ruleCondition match {
        case found: RuleCondition.BudgetAccount =>
          budgetAccountEncoder.unsafeEncode(found, indent, out)
        case other => otherEncoder.unsafeEncode(other, indent, out)
      }
    }
  }

  given JsonDecoder[RuleCondition] =
    JsonDecoder[ast.Json].mapOrFail(json =>
      json.as[Tagged].map(_.field).flatMap {
        case "account" => json.as(using budgetAccountFields.decoder).flatMap(budgetAccountCondition)
        case _         => json.as(using payeeFields.decoder).flatMap(conditionOf)
      }
    )

  /**
    * The fields of all actions together. Which ones are there depends on `type`.
    */
  private final case class ActionFields(
      `type`: String,
      categoryId: Option[CategoryId] = None,
      tagIds: Option[List[TagId]] = None,
      payeeId: Option[PayeeId] = None,
      mode: Option[NoteMode] = None,
      value: Option[String] = None
  ) derives JsonCodec

  given JsonEncoder[Action] = JsonEncoder[ActionFields].contramap {
    case Action.SetCategory(id)          => ActionFields("set_category", categoryId = Some(id))
    case Action.AddTags(ids)             => ActionFields("add_tags", tagIds = Some(ids))
    case Action.SetPayee(id)             => ActionFields("set_payee", payeeId = Some(id))
    case Action.SetNote(noteMode, value) =>
      ActionFields("set_note", mode = Some(noteMode), value = Some(value))
    case Action.ExcludeFromStats => ActionFields("exclude_from_stats")
  }

  given JsonDecoder[Action] = JsonDecoder[ActionFields].mapOrFail(actionFields =>
    actionFields.`type` match {
      case "set_category" =>
        needed("categoryId", actionFields.categoryId).map(Action.SetCategory(_))
      case "add_tags"  => needed("tagIds", actionFields.tagIds).map(Action.AddTags(_))
      case "set_payee" => needed("payeeId", actionFields.payeeId).map(Action.SetPayee(_))
      case "set_note"  =>
        for {
          noteMode <- needed("mode", actionFields.mode)
          value    <- needed("value", actionFields.value)
        } yield Action.SetNote(noteMode, value)
      case "exclude_from_stats" => Right(Action.ExcludeFromStats)
      case other                => Left(s"unknown action type: $other")
    }
  )

}
