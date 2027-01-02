package moneystack.model.money

import java.time.LocalDate

import moneystack.model.Period

/**
  * Exchange rates by pair and date. A pair converts directly, through its inverse, or, when neither
  * is there, through the euro: the European Central Bank only publishes rates of the euro. A date
  * uses the latest rate on or before it, and the earliest rate after it when history starts later.
  *
  * @param loadedFor
  *   the only days it can be asked about, when it doesn't have all rates
  */
final class FxTable private (
    rates: Map[(CurrencyCode, CurrencyCode), DatedValues],
    unit: Boolean,
    loadedFor: Option[Period]
) {

  def rate(
      fromCurrency: CurrencyCode,
      toCurrency: CurrencyCode,
      date: LocalDate
  ): Option[BigDecimal] =
    if (fromCurrency == toCurrency || unit) Some(BigDecimal(1))
    // A mistake of ours. The rate of another day would be a wrong amount that nobody notices
    else if (loadedFor.exists(!_.contains(date)))
      throw IllegalStateException(s"No exchange rates were loaded for $date")
    else {
      val day = date.toEpochDay
      ofPair(fromCurrency, toCurrency, day).orElse(
        for {
          ofFrom <- ofPair(CurrencyCode.EUR, fromCurrency, day).filter(_.signum != 0)
          ofTo   <- ofPair(CurrencyCode.EUR, toCurrency, day)
        } yield ofTo / ofFrom
      )
    }

  /**
    * Without the way through the euro.
    */
  private def ofPair(
      fromCurrency: CurrencyCode,
      toCurrency: CurrencyCode,
      day: Long
  ): Option[BigDecimal] =
    rates
      .get((fromCurrency, toCurrency))
      .flatMap(_.onOrFirstEpochDay(day))
      .orElse(
        rates
          .get((toCurrency, fromCurrency))
          .flatMap(_.onOrFirstEpochDay(day))
          .filter(_.signum != 0)
          .map(BigDecimal(1) / _)
      )

  /**
    * The rate on `first`, and each day until `last` on which it changes. Empty without a rate.
    */
  def steps(
      fromCurrency: CurrencyCode,
      toCurrency: CurrencyCode,
      first: LocalDate,
      last: LocalDate
  ): List[(LocalDate, BigDecimal)] = {
    def changesOf(oneCurrency: CurrencyCode, otherCurrency: CurrencyCode) =
      List((oneCurrency, otherCurrency), (otherCurrency, oneCurrency))
        .flatMap(rates.get)
        .flatMap(_.days)
    val ofPair  = changesOf(fromCurrency, toCurrency)
    val changes =
      if (ofPair.nonEmpty) ofPair
      else changesOf(CurrencyCode.EUR, fromCurrency) ++ changesOf(CurrencyCode.EUR, toCurrency)
    // From a day that is not after any date asked for
    (first :: changes.filter(day => day.isAfter(first) && !day.isAfter(last))).distinct.sorted
      .flatMap(day => rate(fromCurrency, toCurrency, day).map(day -> _))
  }

  def convertOpt(
      amount: BigDecimal,
      fromCurrency: CurrencyCode,
      toCurrency: CurrencyCode,
      date: LocalDate
  ): Option[BigDecimal] = rate(fromCurrency, toCurrency, date).map(amount * _)

}

object FxTable {

  val empty: FxTable = new FxTable(Map.empty, unit = false, None)

  /**
    * Every rate is 1: for checks that only care about quantities, such as validating an edit.
    */
  val unity: FxTable = new FxTable(Map.empty, unit = true, None)

  /**
    * With all rates there are.
    */
  def apply(fxQuotes: List[FxQuote]): FxTable = apply(fxQuotes, None)

  /**
    * With the rates that the days of `period` need.
    */
  def apply(fxQuotes: List[FxQuote], period: Period): FxTable = apply(fxQuotes, Some(period))

  private def apply(fxQuotes: List[FxQuote], loadedFor: Option[Period]): FxTable = {
    if (fxQuotes.isEmpty) return new FxTable(Map.empty, unit = false, loadedFor)
    val grouped =
      scala.collection.mutable.HashMap
        .empty[(CurrencyCode, CurrencyCode), scala.collection.mutable.ArrayBuffer[FxQuote]]
    val first    = fxQuotes.head
    var lastFrom = first.from
    var lastTo   = first.to
    var lastBuf  = new scala.collection.mutable.ArrayBuffer[FxQuote](64)
    grouped.update((lastFrom, lastTo), lastBuf)
    lastBuf += first
    var cursor = fxQuotes.tail
    while (cursor.nonEmpty) {
      val quote = cursor.head
      val buf   =
        if (quote.from == lastFrom && quote.to == lastTo) lastBuf
        else {
          val found = grouped.getOrElseUpdate(
            (quote.from, quote.to),
            new scala.collection.mutable.ArrayBuffer[FxQuote](64)
          )
          lastFrom = quote.from
          lastTo = quote.to
          lastBuf = found
          found
        }
      buf += quote
      cursor = cursor.tail
    }
    val builder = Map.newBuilder[(CurrencyCode, CurrencyCode), DatedValues]
    builder.sizeHint(grouped.size)
    grouped.foreach { (pair, quotes) =>
      builder += pair -> DatedValues.from(quotes)(_.date, _.rate)
    }
    new FxTable(builder.result(), unit = false, loadedFor)
  }

}
