package moneystack.repository.portfolio

import zio.*

import moneystack.model.error.PortfolioError
import moneystack.model.portfolio.*
import moneystack.repository.codecs.given
import moneystack.repository.codecs.portfolio.given
import resourceserver.infra.PostgresDatabase
import resourceserver.model.jose.Subject
import com.augustnagro.magnum.*

/**
  * Property, vehicles and other holdings outside brokerage accounts, plus loans. Scoped to an
  * owner.
  */
final class BalanceSheetRepository(database: PostgresDatabase) {

  private val AssetColumns = SqlLiteral(
    """id, owner_id, kind, name, currency, purchase_price, purchase_date, ownership_bps, acquisition_costs,
       vehicle_class, pace, notes, active, created_at"""
  )

  def createAsset(altAsset: AltAsset): UIO[AltAsset] =
    database.connectOrDie(
      sql"INSERT INTO portfolio.alt_assets ($AssetColumns) VALUES ($altAsset) RETURNING $AssetColumns"
        .returning[AltAsset]
        .run()
        .head
    )

  def assets(owner: Subject): UIO[List[AltAsset]] =
    database.connectOrDie(
      sql"SELECT $AssetColumns FROM portfolio.alt_assets WHERE owner_id = $owner ORDER BY name"
        .query[AltAsset]
        .run()
        .toList
    )

  def setAssetActive(
      owner: Subject,
      altAssetId: AltAssetId,
      active: Boolean
  ): UIO[Option[AltAsset]] =
    database.connectOrDie(
      sql"UPDATE portfolio.alt_assets SET active = $active WHERE id = $altAssetId AND owner_id = $owner RETURNING $AssetColumns"
        .returning[AltAsset]
        .run()
        .headOption
    )

  def upsertValuation(valuation: AltValuation): UIO[Unit] =
    database
      .connectOrDie(
        sql"""INSERT INTO portfolio.alt_valuations (asset_id, valuation_date, value, source) VALUES ($valuation)
            ON CONFLICT (asset_id, valuation_date) DO UPDATE SET value = EXCLUDED.value, source = EXCLUDED.source""".update
          .run()
      )
      .unit

  def valuations(owner: Subject): UIO[List[AltValuation]] =
    database.connectOrDie(
      sql"""SELECT v.asset_id, v.valuation_date, v.value, v.source FROM portfolio.alt_valuations v
            JOIN portfolio.alt_assets a ON a.id = v.asset_id WHERE a.owner_id = $owner ORDER BY v.valuation_date"""
        .query[AltValuation]
        .run()
        .toList
    )

  private val LiabilityColumns = SqlLiteral(
    """id, owner_id, kind, name, currency, principal, annual_rate, term_months, start_date, extra_monthly_payment,
       secured_by, active, created_at, repayment"""
  )

  def createLiability(loan: Liability): UIO[Liability] =
    database.connectOrDie(
      sql"INSERT INTO portfolio.liabilities ($LiabilityColumns) VALUES ($loan) RETURNING $LiabilityColumns"
        .returning[Liability]
        .run()
        .head
    )

  def liabilities(owner: Subject): UIO[List[Liability]] =
    database.connectOrDie(
      sql"SELECT $LiabilityColumns FROM portfolio.liabilities WHERE owner_id = $owner ORDER BY name"
        .query[Liability]
        .run()
        .toList
    )

  def setLiabilityActive(
      owner: Subject,
      liabilityId: LiabilityId,
      active: Boolean
  ): UIO[Option[Liability]] =
    database.connectOrDie(
      sql"UPDATE portfolio.liabilities SET active = $active WHERE id = $liabilityId AND owner_id = $owner RETURNING $LiabilityColumns"
        .returning[Liability]
        .run()
        .headOption
    )

  def upsertStatement(statement: LiabilityStatement): UIO[Unit] =
    database
      .connectOrDie(
        sql"""INSERT INTO portfolio.liability_statements (liability_id, statement_date, balance) VALUES ($statement)
            ON CONFLICT (liability_id, statement_date) DO UPDATE SET balance = EXCLUDED.balance""".update
          .run()
      )
      .unit

  def statements(owner: Subject): UIO[List[LiabilityStatement]] =
    database.connectOrDie(
      sql"""SELECT s.liability_id, s.statement_date, s.balance FROM portfolio.liability_statements s
            JOIN portfolio.liabilities l ON l.id = s.liability_id WHERE l.owner_id = $owner ORDER BY s.statement_date"""
        .query[LiabilityStatement]
        .run()
        .toList
    )

  private val PaymentColumns = SqlLiteral(
    "id, liability_id, payment_date, principal, interest, fees, created_at"
  )

  /**
    * Records what `payment` makes of the loan's statements and payments that are there now. Of two
    * payments at the same moment, the second one waits and then sees the first, so together they
    * can't pay more than is owed.
    */
  def addPayment(liabilityId: LiabilityId)(
      payment: (List[LiabilityStatement], List[LoanPayment]) => Either[PortfolioError, LoanPayment]
  ): IO[PortfolioError, LoanPayment] =
    database.transactOrRollback {
      val _ = sql"SELECT id FROM portfolio.liabilities WHERE id = $liabilityId FOR NO KEY UPDATE"
        .query[LiabilityId]
        .run()
      val statements =
        sql"""SELECT liability_id, statement_date, balance FROM portfolio.liability_statements
              WHERE liability_id = $liabilityId ORDER BY statement_date"""
          .query[LiabilityStatement]
          .run()
      val payments =
        sql"""SELECT $PaymentColumns FROM portfolio.loan_payments
              WHERE liability_id = $liabilityId ORDER BY payment_date, created_at"""
          .query[LoanPayment]
          .run()
      payment(statements.toList, payments.toList).map(p =>
        sql"INSERT INTO portfolio.loan_payments ($PaymentColumns) VALUES ($p) RETURNING $PaymentColumns"
          .returning[LoanPayment]
          .run()
          .head
      )
    }

  /**
    * The payments of all of `owner`'s loans, oldest first.
    */
  def payments(owner: Subject): UIO[List[LoanPayment]] =
    database.connectOrDie(
      sql"""SELECT p.id, p.liability_id, p.payment_date, p.principal, p.interest, p.fees, p.created_at FROM portfolio.loan_payments p
            JOIN portfolio.liabilities l ON l.id = p.liability_id WHERE l.owner_id = $owner ORDER BY p.payment_date, p.created_at"""
        .query[LoanPayment]
        .run()
        .toList
    )

  def deletePayment(
      owner: Subject,
      liabilityId: LiabilityId,
      loanPaymentId: LoanPaymentId
  ): UIO[Boolean] =
    database.connectOrDie(
      sql"""DELETE FROM portfolio.loan_payments p USING portfolio.liabilities l
            WHERE p.id = $loanPaymentId AND p.liability_id = $liabilityId AND l.id = p.liability_id AND l.owner_id = $owner""".update
        .run() > 0
    )

}

object BalanceSheetRepository {

  val layer: URLayer[PostgresDatabase, BalanceSheetRepository] =
    ZLayer.derive[BalanceSheetRepository]

}
