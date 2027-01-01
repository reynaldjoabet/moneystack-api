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
    * PostgreSQL cannot store NUL. Escaped surrogates in JSON must form pairs to be written as
    * UTF-8.
    */
  def text(value: String): Either[String, String] = {
    var i = 0
    while (i < value.length) {
      val c = value.charAt(i)
      if (c == 0) return Left("A text contains the character with the code 0")
      if (Character.isSurrogate(c)) {
        if (i + 1 >= value.length || !Character.isSurrogatePair(c, value.charAt(i + 1)))
          return Left("A text contains an unpaired Unicode surrogate")
        i += 1
      }
      i += 1
    }
    Right(value)
  }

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
    case Json.Str(value) => stringValue(value)
    case _               => Right(())
  }

  // ISO local dates always end in -MM-DD. Avoid a parse exception for every other text.
  def stringValue(value: String): Either[String, Unit] =
    text(value).flatMap { _ =>
      val n = value.length
      if (n >= 10 && value(n - 6) == '-' && value(n - 3) == '-')
        Try(LocalDate.parse(value)).toOption.fold(Right(()))(date(_).map(_ => ()))
      else Right(())
    }

  private def firstProblem[A](values: Iterable[A])(
      check: A => Either[String, Unit]
  ): Either[String, Unit] =
    values.iterator.map(check).find(_.isLeft).getOrElse(Right(()))

}
