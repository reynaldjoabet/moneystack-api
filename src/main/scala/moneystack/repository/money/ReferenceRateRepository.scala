package moneystack.repository.money

import zio.UIO

import moneystack.model.money.FxQuote
import moneystack.repository.ColumnCodecs.given
import resourceserver.infra.CommonDatabase
import com.augustnagro.magnum.*
import com.augustnagro.magnum.pg.PgCodec.given

/**
  * Stores exchange rates for the budget and for the portfolio, which have a table each.
  */
final class ReferenceRateRepository(database: CommonDatabase) {

  /**
    * Adds what is new and corrects what is different, in both tables or in none.
    *
    * @param fxQuotes
    *   at most one for each pair and day
    * @return
    *   how many rows were added or corrected
    */
  def store(fxQuotes: List[FxQuote]): UIO[Int] = {
    val fromCurrencies = fxQuotes.map(fxQuote => fxQuote.from: String)
    val toCurrencies   = fxQuotes.map(fxQuote => fxQuote.to: String)
    val dates          = fxQuotes.map(_.date)
    val rates          = fxQuotes.map(_.rate.bigDecimal.toPlainString)
    database.transact(
      // Rows in the same order as MarketRepository and CatalogRepository, so that two uploads can't deadlock
      List("budget.fx_rates", "portfolio.fx_rates").map { table =>
        sql"""INSERT INTO ${SqlLiteral(table)} AS stored (from_ccy, to_ccy, rate_date, rate)
              SELECT * FROM unnest($fromCurrencies, $toCurrencies, $dates, $rates::numeric[]) AS loaded(from_ccy, to_ccy, rate_date, rate)
              ORDER BY from_ccy, to_ccy, rate_date
              ON CONFLICT (from_ccy, to_ccy, rate_date) DO UPDATE SET rate = EXCLUDED.rate
              WHERE stored.rate <> EXCLUDED.rate""".update.run()
      }.sum
    )
  }

}
