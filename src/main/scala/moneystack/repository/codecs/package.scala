package moneystack.repository.codecs

import java.time.LocalDate
import java.util.UUID

import scala.reflect.ClassTag

import com.augustnagro.magnum.pg.SqlArrayCodec
import com.augustnagro.magnum.DbCodec
import com.github.plokhotnyuk.jsoniter_scala.core.{writeToString, JsonValueCodec}
import moneystack.model.{Email, FreeText, Frequency, JsonCodecs, Title}
import moneystack.model.money.*
import resourceserver.model.jose.Subject

// How the types that several features share are kept in PostgreSQL. A value with a rule is checked
// when it is read: one that fails is a mistake of ours, and not of the caller.

/**
  * A column whose value is checked when it is read.
  */
def checked[A, B](
    codec: DbCodec[A],
    check: A => Either[String, B],
    unwrap: B => A
): DbCodec[B] =
  codec.biMap(
    value =>
      check(value).fold(
        problem => throw IllegalStateException(s"Unexpected value in the database: $problem"),
        identity
      ),
    unwrap
  )

/**
  * Rows of another table that a query returns with the row they belong to, as one `jsonb` value.
  */
def rowsAsJson[A](rows: JsonValueCodec[List[A]]): DbCodec[List[A]] = {
  given JsonValueCodec[List[A]] = rows
  checked(DbCodec[String], JsonCodecs.readStored[List[A]](_), writeToString(_))
}

/**
  * An id in a `uuid` column.
  */
def uuidOf[A](wrap: UUID => A, unwrap: A => UUID): DbCodec[A] = DbCodec[UUID].biMap(wrap, unwrap)

/**
  * An id in a `uuid[]` column or parameter, such as `= ANY(?)`.
  */
def uuidArrayOf[A: ClassTag](wrap: UUID => A, unwrap: A => UUID): SqlArrayCodec[A] =
  new SqlArrayCodec[A] {
    val jdbcTypeName: String = "uuid"
    // The driver reads a uuid[] as an array of UUIDs
    def readArray(array: Object): Array[A] = array.asInstanceOf[Array[UUID]].map(wrap)
    def toArrayObj(entity: A): Object      = unwrap(entity)
  }

/**
  * A text column with one of the names of an enum.
  */
def enumOf[A](parse: String => Either[String, A], render: A => String): DbCodec[A] =
  checked(DbCodec[String], parse, render)

given subject: DbCodec[Subject] = checked(DbCodec[String], Subject.either, identity)

given subjects: SqlArrayCodec[Subject] = new SqlArrayCodec[Subject] {
  val jdbcTypeName: String                     = "text"
  def readArray(array: Object): Array[Subject] =
    array.asInstanceOf[Array[String]].map(Subject.assume(_))
  def toArrayObj(entity: Subject): Object = entity
}

/**
  * A `date[]` parameter. The driver has no type of its own for the days in it, and sends their
  * text.
  */
given dates: SqlArrayCodec[LocalDate] = new SqlArrayCodec[LocalDate] {
  val jdbcTypeName: String                       = "date"
  def readArray(array: Object): Array[LocalDate] =
    array.asInstanceOf[Array[java.sql.Date]].map(_.toLocalDate)
  def toArrayObj(entity: LocalDate): Object = entity.toString
}

given title: DbCodec[Title]           = checked(DbCodec[String], Title.either, identity)
given freeText: DbCodec[FreeText]     = checked(DbCodec[String], FreeText.either, identity)
given email: DbCodec[Email]           = checked(DbCodec[String], Email.either, identity)
given currency: DbCodec[CurrencyCode] = checked(DbCodec[String], CurrencyCode.either, identity)

given amountMinor: DbCodec[AmountMinor] = DbCodec[Long].biMap(AmountMinor.assume, _.value)
given priceMinor: DbCodec[PriceMinor]   = checked(DbCodec[Long], PriceMinor.either, _.value)
given bps: DbCodec[Bps]                 = checked(DbCodec[Int], Bps.either, _.value)
given quantity: DbCodec[Quantity]       = checked(DbCodec[BigDecimal], Quantity.positive, _.value)

given fxQuote: DbCodec[FxQuote] = DbCodec.derived

given frequency: DbCodec[Frequency] = enumOf(Frequency.parse, Frequency.render)

// Those of the types that only PostgreSQL has, such as arrays
export com.augustnagro.magnum.pg.PgCodec.given

// Encrypted tokens and hashes. Otherwise Magnum takes the bytes for a list of numbers
given bytes: DbCodec[Array[Byte]] = DbCodec.ByteArrayCodec
