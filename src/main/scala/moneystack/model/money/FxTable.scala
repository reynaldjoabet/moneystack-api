package moneystack.model.money

import java.time.LocalDate

import scala.collection.immutable.TreeMap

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

/**
  * Exchange rates by pair and date. A pair converts directly or through its inverse; a date uses
  * the latest rate on or before it, and the earliest rate after it when history starts later.
  */
final class FxTable private (
    rates: Map[(CurrencyCode, CurrencyCode), TreeMap[LocalDate, BigDecimal]],
    unit: Boolean
) {

  def rate(from: CurrencyCode, to: CurrencyCode, date: LocalDate): Option[BigDecimal] =
    if (from == to || unit) Some(BigDecimal(1))
    else
      FxTable
        .at(rates.get((from, to)), date)
        .orElse(
          FxTable.at(rates.get((to, from)), date).filter(_.signum != 0).map(BigDecimal(1) / _)
        )

  /**
    * The rate on `first`, and each day until `last` on which it changes. Empty without a rate.
    */
  def steps(
      from: CurrencyCode,
      to: CurrencyCode,
      first: LocalDate,
      last: LocalDate
  ): List[(LocalDate, BigDecimal)] = {
    val changes = List((from, to), (to, from)).flatMap(rates.get).flatMap(_.keysIterator)
    // From a day that is not after any date asked for
    (first :: changes.filter(day => day.isAfter(first) && !day.isAfter(last))).distinct.sorted
      .flatMap(day => rate(from, to, day).map(day -> _))
  }

  def convertOpt(
      amount: BigDecimal,
      from: CurrencyCode,
      to: CurrencyCode,
      date: LocalDate
  ): Option[BigDecimal] = rate(from, to, date).map(amount * _)

}

object FxTable {

  val empty: FxTable = new FxTable(Map.empty, unit = false)

  /**
    * Every rate is 1: for checks that only care about quantities, such as validating an edit.
    */
  val unity: FxTable = new FxTable(Map.empty, unit = true)

  def apply(quotes: List[FxQuote]): FxTable =
    new FxTable(
      quotes
        .groupBy(quote => (quote.from, quote.to))
        .view
        .mapValues(found => TreeMap.from(found.map(quote => quote.date -> quote.rate)))
        .toMap,
      unit = false
    )

  private def at(
      series: Option[TreeMap[LocalDate, BigDecimal]],
      date: LocalDate
  ): Option[BigDecimal] =
    series.flatMap(rates => rates.rangeTo(date).lastOption.orElse(rates.headOption).map(_._2))

}
