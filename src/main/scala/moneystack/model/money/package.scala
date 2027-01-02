package moneystack.model.money

import io.github.iltotore.iron.*
import io.github.iltotore.iron.constraint.all.*

// Amounts, prices and rates, for every feature that deals with money.

/**
  * A currency code of ISO 4217, such as `EUR`. Any three capitals are accepted.
  */
type CurrencyCode = CurrencyCode.T
object CurrencyCode extends RefinedSubtype[String, Match["^[A-Z]{3}$"]] {

  given CanEqual[T, T] = CanEqual.derived

  val USD: CurrencyCode = CurrencyCode("USD")
  val EUR: CurrencyCode = CurrencyCode("EUR")
  val GBP: CurrencyCode = CurrencyCode("GBP")

  private inline def isUpperAscii(c: Char): Boolean = c >= 'A' && c <= 'Z'

  /**
    * Allocation-free validation equivalent to `Match["^[A-Z]{3}$"]` for hot paths such as JDBC
    * codecs.
    */
  def parse(value: String): Either[String, CurrencyCode] =
    if (
      value.length == 3 &&
      isUpperAscii(value.charAt(0)) &&
      isUpperAscii(value.charAt(1)) &&
      isUpperAscii(value.charAt(2))
    ) Right(assume(value))
    else Left(s"Should match ^[A-Z]{3}$$: $value")

}

/**
  * Money in minor units, such as cents. Below zero for an outflow or a loss.
  */
type AmountMinor = AmountMinor.T
object AmountMinor extends RefinedType[Long, Pure] {

  given CanEqual[T, T] = CanEqual.derived

  val Zero: AmountMinor = AmountMinor(0L)

  // The arithmetic throws ArithmeticException on overflow instead of wrapping around to a wrong amount.
  extension (amount: AmountMinor) {

    inline def plus(otherMinor: AmountMinor): AmountMinor =
      assume(Math.addExact(amount.value, otherMinor.value))

    inline def minus(otherMinor: AmountMinor): AmountMinor =
      assume(Math.subtractExact(amount.value, otherMinor.value))

    inline def isZero: Boolean     = amount.value == 0L
    inline def isPositive: Boolean = amount.value > 0L

  }

  extension (amounts: Iterable[AmountMinor]) {

    /**
      * The sum, with overflow checked.
      */
    def total: AmountMinor =
      assume(amounts.foldLeft(0L)((sum, amount) => Math.addExact(sum, amount.value)))

  }

}

/**
  * An amount above zero, such as a price or a payment, in minor units.
  */
type PriceMinor = PriceMinor.T
object PriceMinor extends RefinedType[Long, Positive] {
  given CanEqual[T, T] = CanEqual.derived
}

/**
  * How many of something. Parts of a share or an hour are common, so it has decimals.
  */
type Quantity = Quantity.T
object Quantity extends RefinedType[BigDecimal, Pure] {

  given CanEqual[T, T] = CanEqual.derived

  def positive(value: BigDecimal): Either[String, Quantity] =
    if (value > 0) Right(assume(value)) else Left(s"quantity must be > 0: $value")

}

/**
  * Basis points, 0 to 100 000: 0% to 1000%.
  */
type Bps = Bps.T
object Bps extends RefinedType[Int, GreaterEqual[0] & LessEqual[100_000]] {
  given CanEqual[T, T] = CanEqual.derived
}
