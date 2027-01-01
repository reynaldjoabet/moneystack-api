package moneystack.repository.accounting

import java.sql.SQLException
import java.time.LocalDate
import java.util.UUID

import zio.*
import zio.test.*

import moneystack.http.request.accounting.{
  CreateLedgerAccountRequest,
  CreateMovementRequest,
  CreateReconciliationRequest
}
import moneystack.model.accounting.*
import moneystack.model.error.LedgerError
import moneystack.model.money.PriceMinor
import moneystack.model.Title
import moneystack.repository.codecs.accounting.given
import moneystack.testkit.{AccountingServices, TestServices}
import com.augustnagro.magnum.*
import resourceserver.infra.PostgresDatabase
import resourceserver.model.jose.Subject

/**
  * What somebody can do to the books who has the server's own login to the database, so past all of
  * our code, and what two accountants can do at the same moment.
  */
object LedgerTamperingSpec extends ZIOSpecDefault {

  private val eve = Subject.assume("eve")
  private val day = LocalDate.of(2026, 1, 1)

  private val books = ZIO.service[AccountingServices]

  /**
    * What PostgreSQL says about the work of the server's user; empty when it lets it through.
    */
  private def refusal(work: DbTx ?=> Any): URIO[PostgresDatabase, String] =
    ZIO.serviceWithZIO[PostgresDatabase](_.transact { val _ = work }).fold(messages, _ => "")

  private def messages(failure: Throwable): String =
    Iterator
      .iterate(Option(failure))(_.flatMap(cause => Option(cause.getCause)))
      .takeWhile(_.isDefined)
      .take(10)
      .flatten
      .collect { case error: SQLException => s"${error.getMessage}" }
      .mkString(" ")

  private def received(ledgerAccountId: LedgerAccountId, amount: Long) =
    books.flatMap(
      _.cash.moneyIn(
        CreateMovementRequest(
          ledgerAccountId,
          SystemAccounts.Sales.id,
          PriceMinor.assume(amount),
          day,
          None,
          None,
          None,
          None,
          None
        ),
        eve
      )
    )

  private def bank = books.flatMap(
    _.ledger.createLedgerAccount(
      CreateLedgerAccountRequest(
        AccountCode("1050"),
        Title("Bank"),
        AccountType.Bank,
        None,
        None
      )
    )
  )

  private def line(
      entry: UUID,
      number: Int,
      ledgerAccountId: LedgerAccountId,
      side: String,
      amount: Long
  )(using
      DbTx
  ): Unit = {
    val _ =
      sql"""INSERT INTO accounting.journal_lines (entry_id, line_no, account_id, side, amount_minor, base_amount_minor)
            VALUES ($entry, $number, $ledgerAccountId, $side, $amount, $amount)""".update.run()
  }

  private val login = suite("the server's login to the database")(
    test("cannot add lines to an entry that was posted") {
      for {
        ledgerAccount <- bank
        journalEntry  <- received(ledgerAccount.id, 100L)
        id             = journalEntry.header.id.value
        found         <- refusal {
                   line(id, 3, ledgerAccount.id, "debit", 1000000L)
                   line(id, 4, SystemAccounts.Sales.id, "credit", 1000000L)
                 }
        afterJournalEntry <- books.flatMap(_.ledger.entry(journalEntry.header.id))
      } yield assertTrue(
        found.contains("was posted before"),
        afterJournalEntry.map(_.lines.size).contains(2)
      )
    },
    test("cannot post an entry that does not balance, also not after the check has run") {
      for {
        ledgerAccount <- bank
        id             = UUID.randomUUID()
        found         <-
          refusal {
            val _ =
              sql"""INSERT INTO accounting.journal_entries (id, entry_date, currency, exchange_rate, source)
                    VALUES ($id, $day, 'USD', 1, 'manual')""".update.run()
            line(id, 1, ledgerAccount.id, "debit", 5L)
            line(id, 2, SystemAccounts.Sales.id, "credit", 5L)
            val _ = sql"SET CONSTRAINTS ALL IMMEDIATE".update.run()
            val _ = sql"SET CONSTRAINTS ALL DEFERRED".update.run()
            line(id, 3, ledgerAccount.id, "debit", 1000000L)
          }
      } yield assertTrue(found.contains("is unbalanced"))
    },
    test("cannot change the amounts of an invoice or a payment, only void them") {
      ZIO
        .foreach(
          List[DbTx ?=> Int](
            sql"UPDATE accounting.documents SET total_minor = 1, subtotal_minor = 1".update.run(),
            sql"UPDATE accounting.settlements SET total_minor = 1".update.run(),
            sql"UPDATE accounting.documents SET voided_on = issue_date".update.run(),
            sql"UPDATE accounting.settlements SET voided_on = settle_date".update.run()
          )
        )(work => refusal(work))
        .map { found =>
          val (amounts, voids) = found.splitAt(2)
          assertTrue(amounts.forall(_.contains("permission denied")), voids == List("", ""))
        }
    }
  )

  private val sameMoment =
    test("a reconciliation does not lose a line while it is closed") {
      for {
        accounting    <- books
        ledgerAccount <- bank
        journalEntry  <- received(ledgerAccount.id, 100L)
        line           = List(journalEntry.header.id -> 1)
        database      <- ZIO.service[PostgresDatabase]
        opened        <- accounting.cash.startReconciliation(
                    CreateReconciliationRequest(ledgerAccount.id, day, day, 100L),
                    eve
                  )
        reconciliationId = opened.reconciliation.id
        _               <- accounting.cash.setCleared(reconciliationId, line, cleared = true)
        locked          <- Promise.make[Nothing, Unit]
        // Somebody closes it, and has not finished yet
        closing <- database.transact {
                     val _ = WorkflowRepository.close(reconciliationId, java.time.Instant.EPOCH)
                     Unsafe.unsafe { implicit unsafe =>
                       val _ = Runtime.default.unsafe.run(locked.succeed(()))
                     }
                     // Until the other request waits for this one, or has gone past it
                     val _ = sql"""SELECT count(*) FROM generate_series(1, 20) AS step,
                           LATERAL (SELECT pg_sleep(0.05 + step * 0)) AS pause""".query[Long].run()
                   }.fork
        _                       <- locked.await
        late                    <- accounting.cash.setCleared(reconciliationId, line, cleared = false).either
        _                       <- closing.join
        afterReconciliationView <- accounting.cash.reconciliation(reconciliationId)
      } yield assertTrue(
        late.left.toOption.contains(LedgerError.ReconciliationClosed),
        afterReconciliationView.differenceMinor == 0L
      )
    }

  def spec = suite("LedgerTamperingSpec")(login, sameMoment)
    .provide(TestServices.accounting) @@ TestAspect.withLiveClock

}
