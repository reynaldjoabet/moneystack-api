package moneystack.repository.money

import moneystack.model.money.{CurrencyCode, FxQuote}
import moneystack.model.Period
import moneystack.repository.ColumnCodecs.given
import com.augustnagro.magnum.*
import com.augustnagro.magnum.pg.PgCodec.given

/**
  * Reads the exchange rates of the budget and of the portfolio, which have a table each.
  */
object FxRateQuery {

  val BudgetRates: SqlLiteral    = SqlLiteral("budget.fx_rates")
  val PortfolioRates: SqlLiteral = SqlLiteral("portfolio.fx_rates")

  /**
    * What an `FxTable` needs to convert between these pairs on the days of `period`: the rates of
    * those days, the last one before them, and the first one after them, for a pair whose rates
    * start later. There are rates since 1999, and reading all of them took longer than everything
    * else in most reports.
    */
  def ratesFor(
      table: SqlLiteral,
      currencyPairs: List[(CurrencyCode, CurrencyCode)],
      period: Period
  )(using DbCon): List[FxQuote] = {
    val pairs          = currencyPairs.filter((from, to) => from != to).distinct
    val fromCurrencies = pairs.map((from, _) => from: String)
    val toCurrencies   = pairs.map((_, to) => to: String)
    if (pairs.isEmpty) Nil
    else
      sql"""SELECT needed.from_ccy, needed.to_ccy, needed.rate_date, needed.rate
            FROM unnest($fromCurrencies::bpchar[], $toCurrencies::bpchar[]) AS pair(from_ccy, to_ccy)
            CROSS JOIN LATERAL (
              (SELECT * FROM $table WHERE from_ccy = pair.from_ccy AND to_ccy = pair.to_ccy
                 AND rate_date BETWEEN ${period.from} AND ${period.to})
              UNION ALL
              (SELECT * FROM $table WHERE from_ccy = pair.from_ccy AND to_ccy = pair.to_ccy
                 AND rate_date < ${period.from} ORDER BY rate_date DESC LIMIT 1)
              UNION ALL
              (SELECT * FROM $table WHERE from_ccy = pair.from_ccy AND to_ccy = pair.to_ccy
                 AND rate_date > ${period.to} ORDER BY rate_date LIMIT 1)
            ) AS needed""".query[FxQuote].run().toList
  }

}
