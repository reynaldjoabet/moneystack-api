package moneystack.model.money

import java.time.LocalDate

import zio.json.{DeriveJsonCodec, JsonCodec}

import io.github.iltotore.iron.zioJson.given

/**
  * One unit of `from` is worth `rate` units of `to` from `date` onwards.
  */
final case class FxQuote(from: CurrencyCode, to: CurrencyCode, date: LocalDate, rate: BigDecimal)
    derives CanEqual

object FxQuote {

  // Here and not where it is used: `DeriveJsonCodec` does not see the fields through a type alias, compiles, and then
  // throws for every document
  given JsonCodec[FxQuote] = DeriveJsonCodec.gen[FxQuote]

}
