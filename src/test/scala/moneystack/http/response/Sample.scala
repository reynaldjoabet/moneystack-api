package moneystack.http.response

import java.time.{Instant, LocalDate, YearMonth}
import java.util.UUID

import scala.compiletime.summonInline

import io.github.iltotore.iron.RefinedType
import moneystack.model.budget.{CategoryId, CategoryTotal}

/**
  * Examples of a type with every optional value and every list filled, so that its JSON has all of
  * its fields. The values mean nothing: rules of refined types are not checked.
  *
  * @param values
  *   one, or for an enum one of each case
  */
final case class Sample[A](values: List[A])

object Sample extends SampleOfProducts {

  private def one[A](value: A): Sample[A] = Sample(List(value))

  given Sample[String]     = one("x")
  given Sample[Boolean]    = one(true)
  given Sample[Int]        = one(1)
  given Sample[Long]       = one(1L)
  given Sample[BigDecimal] = one(BigDecimal(1))
  given Sample[UUID]       = one(new UUID(0L, 1L))
  given Sample[Instant]    = one(Instant.EPOCH)
  given Sample[LocalDate]  = one(LocalDate.EPOCH)
  given Sample[YearMonth]  = one(YearMonth.of(2026, 1))

  // It contains itself
  given Sample[CategoryTotal] = {
    val subcategory =
      CategoryTotal(Some(CategoryId.assume(new UUID(0L, 1L))), "x", 1L, BigDecimal(1), Nil)
    one(subcategory.copy(subcategories = List(subcategory)))
  }

  given option[A](using sample: Sample[A]): Sample[Option[A]] = one(sample.values.headOption)
  given list[A](using sample: Sample[A]): Sample[List[A]]     = one(sample.values)

  given map[A](using sample: Sample[A]): Sample[Map[String, A]] =
    one(sample.values.take(1).map("key" -> _).toMap)

  inline given refined[A](using mirror: RefinedType.Mirror[A]): Sample[A] =
    Sample(summonInline[Sample[mirror.BaseType]].values.asInstanceOf[List[A]])

}
