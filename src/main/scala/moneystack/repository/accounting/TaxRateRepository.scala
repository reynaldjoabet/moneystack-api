package moneystack.repository.accounting

import moneystack.model.accounting.*
import moneystack.repository.accounting.AccountingColumnCodecs.given
import com.augustnagro.magnum.*

object TaxRateRepository {

  private val Columns = SqlLiteral("id, code, name, rate_bps, active, created_at")

  /**
    * `None` when the code is taken, also by a request at the same moment (the unique key decides).
    */
  def create(taxRate: TaxRate)(using DbCon): Option[TaxRate] =
    sql"INSERT INTO accounting.tax_rates ($Columns) VALUES ($taxRate) ON CONFLICT (code) DO NOTHING RETURNING $Columns"
      .returning[TaxRate]
      .run()
      .headOption

  def list(using DbCon): List[TaxRate] =
    sql"SELECT $Columns FROM accounting.tax_rates ORDER BY code".query[TaxRate].run().toList

  def setActive(taxRateId: TaxRateId, active: Boolean)(using DbCon): Option[TaxRate] =
    sql"UPDATE accounting.tax_rates SET active = $active WHERE id = $taxRateId RETURNING $Columns"
      .returning[TaxRate]
      .run()
      .headOption

}
