package moneystack.http.response

import scala.compiletime.{constValue, summonInline}
import scala.deriving.Mirror

import zio.json.ast.Json
import zio.json.DecoderOps

import com.github.plokhotnyuk.jsoniter_scala.core.writeToString

/**
  * The JSON that a type is answered as.
  */
final case class ResponseFields(typeName: String, examples: List[Json])

object ResponseFields {

  // A function for each sample, because together they are too long for one method of the JVM
  inline def of[A](using
      mirror: Mirror.Of[A],
      encoder: ResponseEncoder[A]
  ): ResponseFields =
    encoded(constValue[mirror.MirroredLabel], () => summonInline[Sample[A]], encoder)

  private def encoded[A](
      typeName: String,
      sample: () => Sample[A],
      encoder: ResponseEncoder[A]
  ): ResponseFields =
    ResponseFields(
      typeName,
      sample().values.map(value =>
        writeToString(value)(using encoder)
          .fromJson[Json]
          .fold(problem => throw IllegalStateException(s"$typeName: $problem"), identity)
      )
    )

  /**
    * One line for each type, with the names of its fields in alphabetical order. The fields of a
    * part are only shown when the part has no line of its own.
    */
  def describe(all: List[ResponseFields]): List[String] = {
    val withOwnLine = all.map(each => namesOf(each.examples)).toSet

    def fieldsOf(examples: List[Json]): String = {
      val fields = examples.flatMap(objects).flatMap(_.fields)
      fields
        .groupMap(_._1)(_._2)
        .toList
        .sortBy(_._1)
        .map { (name, values) =>
          val names = namesOf(values)
          if (names.isEmpty || withOwnLine(names)) name else s"$name(${fieldsOf(values)})"
        }
        .mkString(", ")
    }

    all.sortBy(_.typeName).map(each => s"${each.typeName}: ${fieldsOf(each.examples)}")
  }

  private def namesOf(examples: List[Json]): Set[String] =
    examples.flatMap(objects).flatMap(_.fields.map(_._1)).toSet

  private def objects(json: Json): List[Json.Obj] = json match {
    case found: Json.Obj    => List(found)
    case Json.Arr(elements) => elements.toList.flatMap(objects)
    case _                  => Nil
  }

}
