package moneystack.model.money

import scala.util.Try

/**
  * Reads a number that comes from outside.
  */
object DecimalText {

  // More than any amount, price or rate has
  private val MaxDigits = 99

  // The columns for money have 14 digits before the point, and those for rates 10 after it
  private val TooLarge = BigDecimal("1e14")
  private val Smallest = BigDecimal("1e-10")

  /**
    * Refuses numbers such as `1e1000000000`. They are short, but rounding one makes a number with a
    * billion digits.
    */
  def parse(text: String): Option[BigDecimal] =
    Try(BigDecimal(text)).toOption.flatMap(inRange)

  /**
    * None for a number that no column can hold, or that would be stored as 0 without being 0.
    */
  def inRange(number: BigDecimal): Option[BigDecimal] =
    Option.when(
      number.scale.abs <= MaxDigits && number.precision <= MaxDigits &&
        (number.signum == 0 || (number.abs >= Smallest && number.abs < TooLarge))
    )(number)

}
