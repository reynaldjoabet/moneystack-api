package bench

import java.time.LocalDate
import java.util.concurrent.TimeUnit
import java.util.UUID

import moneystack.model.budget.*
import moneystack.model.money.CurrencyCode
import org.openjdk.jmh.annotations.*

/**
  * Reading a file of a bank with 5,000 transactions, before anything is stored.
  */
@State(Scope.Benchmark)
@BenchmarkMode(Array(Mode.AverageTime))
@OutputTimeUnit(TimeUnit.MILLISECONDS)
class StatementBench {

  private val rows = List.tabulate(5000)(n =>
    (LocalDate.of(2025, 1, 1).plusDays(n / 14L), s"-${n % 300 + 1}.${10 + n % 90}", s"Shop $n")
  )

  private val csv = rows
    .map((date, amount, title) => s"$date,$amount,$title,Food")
    .mkString("date,amount,title,category\n", "\n", "\n")

  private val ofx = rows.zipWithIndex
    .map { case ((date, amount, title), n) =>
      s"<STMTTRN><TRNTYPE>DEBIT<DTPOSTED>${date.toString.replace("-", "")}<TRNAMT>$amount<FITID>$n<NAME>$title</STMTTRN>"
    }
    .mkString("<OFX><STMTRS><CURDEF>USD<BANKTRANLIST>\n", "\n", "\n</BANKTRANLIST></STMTRS></OFX>")

  private val qif = rows
    .map((date, amount, title) =>
      s"D${date.getDayOfMonth}/${date.getMonthValue}/${date.getYear}\nT$amount\nP$title\n^"
    )
    .mkString("!Type:Bank\n", "\n", "\n")

  private val budgetAccountId = BudgetAccountId.assume(UUID(1L, 1L))
  private val statementRows   = BudgetCsv.parse(csv).rows

  // Or the benchmarks would measure how fast a file is refused
  if (List(readCsv(), readOfx(), readQif()).exists(_.rows.size != 5000))
    throw IllegalStateException("Not all transactions were read")

  @Benchmark
  def readCsv(): ParsedStatement = BudgetCsv.parse(csv)

  @Benchmark
  def readOfx(): ParsedStatement = OfxStatement.parse(ofx, CurrencyCode.USD)

  @Benchmark
  def readQif(): ParsedStatement = QifStatement.parse(qif, None)

  @Benchmark
  def importKeys(): Any = statementRows.map(_.key(budgetAccountId))

}
