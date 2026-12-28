package moneystack.model

import java.time.LocalDate

import scala.util.Try

import zio.json.ast.Json

import moneystack.model.money.DecimalText

/**
  * What the features accept in a body, a query or a CSV file, whatever the field is. Values outside
  * of this fit no column of the database, or make later sums fail. An amount that is too large in a
  * shared account would then break the reports of everyone who uses the account.
  */
object InputLimits {

  private val FirstYear = 1900
  private val LastYear  = 2200

  /**
    * What is wrong with the text. PostgreSQL cannot store the character with the code 0.
    */
  def text(value: String): Either[String, String] =
    Either.cond(value.indexOf(0) < 0, value, "A text contains the character with the code 0")

  def date(value: LocalDate): Either[String, LocalDate] =
    Either.cond(
      value.getYear >= FirstYear && value.getYear <= LastYear,
      value,
      s"A date is not from $FirstYear to $LastYear"
    )

  /**
    * Checks every value of the document, so that a new field cannot be forgotten. A text that is a
    * date and nothing else counts as a date, also in a field such as a title.
    */
  def document(json: Json): Either[String, Unit] = json match {
    case Json.Obj(fields) =>
      firstProblem(fields)((name, value) => text(name).flatMap(_ => document(value)))
    case Json.Arr(elements) => firstProblem(elements)(document)
    case Json.Num(number)   =>
      DecimalText.inRange(number).toRight("A number is too large or too small").map(_ => ())
    case Json.Str(value) =>
      text(value).flatMap(_ =>
        Try(LocalDate.parse(value)).toOption.fold(Right(()))(date(_).map(_ => ()))
      )
    case _ => Right(())
  }

  private def firstProblem[A](values: Iterable[A])(
      check: A => Either[String, Unit]
  ): Either[String, Unit] =
    values.iterator.map(check).find(_.isLeft).getOrElse(Right(()))

}
