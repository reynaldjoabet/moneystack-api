package moneystack.model.budget

import zio.json.*

import com.github.plokhotnyuk.jsoniter_scala.core.{JsonReader, JsonValueCodec, JsonWriter}
import moneystack.model.JsonCodecs
import io.github.iltotore.iron.zioJson.given

/**
  * JSON for rule conditions and actions, used both on the wire and in the `conditions` and
  * `actions` columns. Conditions are tagged by `field`, actions by `type`.
  */
object RuleJson {

  /**
    * The fields of all conditions together. Which ones are there depends on `field`.
    */
  private[moneystack] final case class ConditionFields[Id](
      field: String,
      operator: Option[String] = None,
      values: Option[List[String]] = None,
      ids: Option[List[Id]] = None,
      min: Option[Long] = None,
      max: Option[Long] = None,
      value: Option[TransactionKind] = None
  )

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
      conditionFields: ConditionFields[java.util.UUID]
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
        } yield RuleCondition.Payee(in, payeeIds.map(PayeeId.assume))
      case "account" =>
        for {
          in  <- membershipOf(conditionFields.operator)
          ids <- needed("ids", conditionFields.ids)
        } yield RuleCondition.BudgetAccount(in, ids.map(BudgetAccountId.assume))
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

  private[moneystack] def conditionFields(
      condition: RuleCondition
  ): ConditionFields[java.util.UUID] = condition match {
    case RuleCondition.Text(textField, textOperator, values) =>
      ConditionFields(
        TextField.render(textField),
        Some(TextOperator.render(textOperator)),
        values = Some(values)
      )
    case RuleCondition.Payee(in, payeeIds) =>
      ConditionFields("payee", Some(membership(in)), ids = Some(payeeIds.map(_.value)))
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
    case RuleCondition.BudgetAccount(in, ids) =>
      ConditionFields("account", Some(membership(in)), ids = Some(ids.map(_.value)))
  }

  given JsonEncoder[RuleCondition] =
    DeriveJsonEncoder.gen[ConditionFields[java.util.UUID]].contramap(conditionFields)

  given JsonDecoder[RuleCondition] =
    DeriveJsonDecoder.gen[ConditionFields[java.util.UUID]].mapOrFail(conditionOf)

  /**
    * The fields of all actions together. Which ones are there depends on `type`.
    */
  private[moneystack] final case class ActionFields(
      `type`: String,
      categoryId: Option[CategoryId] = None,
      tagIds: Option[List[TagId]] = None,
      payeeId: Option[PayeeId] = None,
      mode: Option[NoteMode] = None,
      value: Option[String] = None
  ) derives JsonCodec

  private[moneystack] def actionFields(action: Action): ActionFields = action match {
    case Action.SetCategory(id)          => ActionFields("set_category", categoryId = Some(id))
    case Action.AddTags(ids)             => ActionFields("add_tags", tagIds = Some(ids))
    case Action.SetPayee(id)             => ActionFields("set_payee", payeeId = Some(id))
    case Action.SetNote(noteMode, value) =>
      ActionFields("set_note", mode = Some(noteMode), value = Some(value))
    case Action.ExcludeFromStats => ActionFields("exclude_from_stats")
  }

  given JsonEncoder[Action] = JsonEncoder[ActionFields].contramap(actionFields)

  private def actionOf(actionFields: ActionFields): Either[String, Action] =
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

  given JsonDecoder[Action] = JsonDecoder[ActionFields].mapOrFail(actionOf)

  object Codecs {

    import io.github.iltotore.iron.jsoniter.given
    import JsonCodecs.keyed

    private def mapped[A, B](
        codec: JsonValueCodec[B],
        parse: B => Either[String, A],
        fields: A => B
    ): JsonValueCodec[A] =
      new JsonValueCodec[A] {
        def nullValue: A                               = null.asInstanceOf[A]
        def decodeValue(in: JsonReader, default: A): A =
          parse(codec.decodeValue(in, codec.nullValue))
            .fold(_ => in.decodeError("invalid rule"), identity)
        def encodeValue(value: A, out: JsonWriter): Unit = codec.encodeValue(fields(value), out)
      }

    given JsonValueCodec[RuleCondition] =
      mapped(JsonCodecs.stored[ConditionFields[java.util.UUID]], conditionOf, conditionFields)

    given JsonValueCodec[Action] = mapped(JsonCodecs.stored[ActionFields], actionOf, actionFields)

  }

}
