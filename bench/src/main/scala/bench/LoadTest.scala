package bench

import java.lang.management.ManagementFactory
import java.nio.charset.StandardCharsets.UTF_8
import java.nio.file.{Files, Path}
import java.util.concurrent.TimeUnit

import zio.*

import moneystack.testkit.TestApiServer
import resourceserver.testkit.{TestDatabase, TestHttpClient, TestResourceServer}
import resourceserver.testkit.TestHttpClient.Reply

/**
  * The whole server, with a database of its own in Docker, under the requests of the application.
  * Each request is sent as a real client does it: with an access token and a new DPoP proof.
  *
  * {{{
  *   bench/runMain bench.LoadTest [seconds for each request] [callers] [part of a path] [folder for the answers]
  * }}}
  *
  * The client is in the same JVM, so the numbers are for comparing two versions, not for how many
  * users a server can have. What a request costs without any report is in the first line, `/me`.
  */
object LoadTest extends ZIOAppDefault {

  private val Scopes =
    "profile:read portfolio:read portfolio:write budget:read budget:write notifications:read"

  private val year  = "from=2026-01-01&to=2026-12-28"
  private val years = s"from=${BenchData.From}&to=${BenchData.To}"
  private val month = "from=2026-12-01&to=2026-12-28"

  /**
    * What the pages of the application ask for.
    */
  private val paths = List(
    "/me",
    "/notifications",
    "/budget/accounts",
    "/budget/categories",
    s"/budget/transactions?$month",
    s"/budget/transactions?$year&q=shop",
    "/budget/budgets",
    "/budget/objectives",
    "/budget/upcoming?days=30",
    s"/budget/calendar?$month",
    s"/budget/transfers/suggestions?$year",
    "/budget/recurring-transactions/suggestions",
    s"/budget/insights/summary?$month",
    s"/budget/insights/categories?$year",
    s"/budget/insights/trend?$years&bucket=month",
    s"/budget/insights/pivot?$year&lines=category&columns=month",
    "/budget/insights/balances",
    s"/budget/insights/balance-history?$years",
    "/portfolio/watchlist",
    "/portfolio/holdings",
    s"/portfolio/history?$year",
    s"/portfolio/performance?$years",
    s"/portfolio/income?$years",
    "/portfolio/allocation?taxonomy=region",
    "/portfolio/net-worth",
    s"/portfolio/net-worth/history?$years"
  )

  /**
    * Changes, after all the reading, because each one adds a row.
    */
  private val changes = List(
    "/budget/transactions" ->
      s"""{"budgetAccountId":"${BenchData.BudgetAccount}","kind":"expense","amountMinor":1234,"date":"2026-12-28","title":"Bench"}""",
    "/portfolio/activities" ->
      s"""{"accountId":"${BenchData.InvestmentAccount}","symbol":"SYM2","kind":"buy","date":"2026-12-28","quantity":1,"unitPrice":10,"currency":"USD"}"""
  )

  private val Header = "   req/s    p50 ms    p99 ms    MB/req    KB out  status"

  /**
    * @param allocated
    *   bytes, by the client too
    */
  private final case class Measured(
      latencies: Chunk[Long],
      nanos: Long,
      allocated: Long,
      reply: Reply,
      statuses: Set[Int]
  )

  /**
    * Sends requests of one user, who has a nonce already.
    */
  private final class Client(server: TestResourceServer, token: String, nonce: String) {

    /**
      * @param newRow
      *   sent with a POST. Without it, this is a GET
      */
    def send(path: String, newRow: Option[String]): Task[Reply] = {
      val method = newRow.fold("GET")(_ => "POST")
      server
        .newProof(
          token,
          Some(nonce),
          _ ++ Map(
            "htm" -> s"\"$method\"",
            "htu" -> s"\"https://api.example/v1${path.takeWhile(_ != '?')}\""
          )
        )
        .flatMap(proof =>
          TestHttpClient.send(
            server.port,
            path,
            List("Authorization" -> s"DPoP $token", "DPoP" -> proof),
            method,
            newRow.getOrElse("")
          )
        )
    }

  }

  // New ones for each path, because both expire after some minutes
  private def client(server: TestResourceServer): Task[Client] =
    for {
      token <-
        server.newToken(_ ++ Map("scope" -> s"\"$Scopes\"", "sub" -> s"\"${BenchData.User}\""))
      nonce <- server.nonce(token)
    } yield Client(server, token, nonce)

  private def measure(send: Task[Reply], callers: Int, duration: Duration): Task[Measured] =
    for {
      before <- ZIO.succeed(allocatedBytes)
      start  <- Clock.nanoTime
      timed   = for {
                begin <- Clock.nanoTime
                reply <- send
                end   <- Clock.nanoTime
              } yield (elapsedNanos = end - begin, reply = reply)
      // Always at least one
      ofCallers <-
        ZIO.foreachPar(Chunk.fromIterable(1 to callers))(_ =>
          timed.repeat(
            Schedule.collectAll[(elapsedNanos: Long, reply: Reply)] <*
              Schedule.recurWhileZIO((_: Any) => Clock.nanoTime.map(_ - start < duration.toNanos))
          )
        )
      end         <- Clock.nanoTime
      after       <- ZIO.succeed(allocatedBytes)
      measurements = ofCallers.flatten
    } yield Measured(
      measurements.map(_.elapsedNanos).sorted,
      end - start,
      after - before,
      measurements.head.reply,
      measurements.map(_.reply.status).toSet
    )

  private def allocatedBytes: Long = ManagementFactory.getThreadMXBean match {
    case threads: com.sun.management.ThreadMXBean => threads.getTotalThreadAllocatedBytes
    case _                                        => 0L
  }

  private def line(path: String, measured: Measured): String = {
    val latencies                 = measured.latencies
    val count                     = latencies.size
    def percentile(share: Double) = latencies(((count - 1) * share).toInt) / 1e6
    f"${count / (measured.nanos / 1e9)}%8.1f ${percentile(0.5)}%9.1f ${percentile(0.99)}%9.1f " +
      f"${measured.allocated / 1e6 / count}%9.2f ${measured.reply.body.length / 1e3}%9.1f " +
      f"${measured.statuses.toList.sorted.mkString(",")}%7s  $path"
  }

  def run: ZIO[ZIOAppArgs & Scope, Any, Unit] =
    for {
      arguments    <- getArgs
      duration      = Duration(arguments.headOption.fold(1L)(_.toLong), TimeUnit.SECONDS)
      callers       = arguments.lift(1).fold(1)(_.toInt)
      part          = arguments.lift(2).getOrElse("")
      answers       = arguments.lift(3).map(Path.of(_))
      requests      = paths.map(_ -> None) ++ changes.map((path, newRow) => path -> Some(newRow))
      testDatabase <- TestDatabase.scoped()
      _            <- BenchData.insert(testDatabase)
      server       <- TestApiServer.start(Some(testDatabase))
      _            <- Console.printLine(
             s"$callers callers, ${duration.toSeconds} s for each request after as long a warm-up"
           )
      _     <- Console.printLine(Header)
      lines <-
        ZIO.foreach(requests.filter((path, _) => path.contains(part)))((path, newRow) =>
          for {
            client   <- client(server)
            _        <- measure(client.send(path, newRow), callers, duration)
            measured <- measure(client.send(path, newRow), callers, duration)
            _        <- Console.printLine(line(path, measured))
            // Those of a change have an id that is new in every run
            _ <- ZIO.foreachDiscard(answers.filter(_ => newRow.isEmpty))(
                   write(_, path.replaceAll("[^A-Za-z0-9]+", "_"), measured.reply.body)
                 )
          } yield line(path, measured)
        )
      _ <- ZIO.foreachDiscard(answers)(
             write(_, "results.txt", (Header :: lines).mkString("", "\n", "\n"))
           )
    } yield ()

  private def write(folder: Path, name: String, text: String): Task[Unit] =
    ZIO
      .attemptBlocking(
        Files.write(Files.createDirectories(folder).resolve(name), text.getBytes(UTF_8))
      )
      .unit

}
