package bench

import java.nio.charset.StandardCharsets.UTF_8
import java.time.LocalDate
import java.util.concurrent.TimeUnit

import moneystack.http.request.portfolio.{ImportClosePricesRequest, given}
import moneystack.http.request.RequestDecoder
import moneystack.model.portfolio.ClosePrice
import moneystack.model.InputLimits
import org.openjdk.jmh.annotations.*
import resourceserver.model.JsonReader

/**
  * Compare the validated request paths before any database work.
  */
@State(Scope.Thread)
@BenchmarkMode(Array(Mode.Throughput))
@OutputTimeUnit(TimeUnit.SECONDS)
class JsonImportBench {

  @Param(Array("1", "1000"))
  var rows: Int = 0

  private val decoder = summon[RequestDecoder[ImportClosePricesRequest]]
  private var bytes   = Array.emptyByteArray

  @Setup
  def setup(): Unit = {
    val first = LocalDate.of(2022, 1, 1)
    bytes = List
      .tabulate(rows)(i =>
        s"""{"date":"${first.plusDays(i.toLong)}","close":${i + 1}.1234567891}"""
      )
      .mkString("[", ",", "]")
      .getBytes(UTF_8)
    require(direct().exists(_.size == rows) && direct() == tree())
  }

  @Benchmark
  def tree(): Either[String, List[ClosePrice]] =
    JsonReader
      .readTree(bytes)
      .flatMap(InputLimits.document)
      .flatMap(_ => JsonReader.read[List[ClosePrice]](bytes))

  @Benchmark
  def direct(): Either[String, List[ClosePrice]] = decoder.read(bytes).map(_.prices)

}
