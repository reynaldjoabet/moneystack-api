package bench

import java.lang.management.ManagementFactory
import java.nio.charset.StandardCharsets.UTF_8
import java.nio.file.{Files, Path}
import java.security.Signature
import java.util.UUID

import scala.concurrent.duration.{FiniteDuration, SECONDS}
import scala.sys.process.Process

import zio.*

import com.augustnagro.magnum.*
import moneystack.bench.LimitedServer
import resourceserver.model.{ConcurrentRequestLimit, NonNegativeDuration}
import resourceserver.model.database.PoolSize
import resourceserver.testkit.{TestDatabase, TestHttpClient}
import resourceserver.testkit.TestCredentials.{base64, clientKey, sha256, token}

/**
  * How many requests one server answers, and which limits suit it. Many users ask for ordinary
  * pages at the same moment, with more and more callers.
  *
  * {{{
  *   bench/runMain bench.LimitsTest [seconds for each line] [pool sizes] [callers] [MAX_CONCURRENT_REQUESTS] [INTROSPECTION_CACHE_SECONDS]
  *   bench/runMain bench.LimitsTest 5 8 8,32,100,200,300 200 0
  * }}}
  *
  * All requests are signed before they are sent, and `wrk` sends them, so the client takes little
  * of the processor. A caller that gets 503 waits a second, as `Retry-After` says. Needs `wrk` in
  * the PATH.
  */
object LimitsTest extends ZIOAppDefault {

  private val Scopes =
    "profile:read portfolio:read portfolio:write budget:read budget:write notifications:read"

  private val SenderThreads = 4

  // More than a server answers. When they are used up, the line says so
  private val RequestsPerSecond = 2000

  private val Users = 501

  private val year  = "from=2026-01-01&to=2026-12-28"
  private val month = "from=2026-12-01&to=2026-12-28"

  /**
    * What people open, and how often compared with each other. A guess, because nobody has used the
    * application yet.
    */
  private val pages: Vector[String] = Vector(
    "/me"                                -> 1,
    "/notifications"                     -> 2,
    "/budget/accounts"                   -> 3,
    "/budget/categories"                 -> 2,
    s"/budget/transactions?$month"       -> 5,
    s"/budget/insights/summary?$month"   -> 3,
    s"/budget/insights/categories?$year" -> 1,
    "/budget/budgets"                    -> 2,
    "/budget/upcoming?days=30"           -> 1,
    "/portfolio/watchlist"               -> 1,
    "/portfolio/holdings"                -> 3,
    s"/portfolio/history?$year"          -> 1,
    "/portfolio/net-worth"               -> 2
  ).flatMap((path, times) => Vector.fill(times)(path))

  // One of so many requests records a transaction
  private val RequestsPerChange = 25

  // One of so many requests is from the user with 15,000 transactions
  private val RequestsPerLargeUser = 100

  /**
    * A portfolio for the other users too, whom [[BenchData]] gives only a budget.
    */
  private def insertPortfolios(testDatabase: TestDatabase): UIO[Unit] = testDatabase.transact {
    List(
      s"""INSERT INTO portfolio.accounts (id, owner_id, name, kind, tracking, currency, created_at)
         SELECT md5('limits' || n)::uuid, 'user' || n, 'Broker', 'brokerage', 'activities', 'USD', '2022-01-01'
         FROM generate_series(2, $Users) n""",
      s"""INSERT INTO portfolio.activities (id, account_id, asset_id, kind, activity_date, quantity, unit_price, currency, created_at)
         SELECT md5('limits' || n || '-' || k)::uuid, md5('limits' || n)::uuid, asset.id, 'buy',
                date '2022-01-01' + k * 17, 1 + k % 5, 60 + k % 40, asset.currency, '2022-01-01'
         FROM generate_series(2, $Users) n, generate_series(1, 100) k
         JOIN portfolio.assets asset ON asset.symbol = 'SYM' || k % 10 + 1""",
      "ANALYZE"
    ).foreach { statement =>
      val _ = Frag(statement, Nil, FragWriter.empty).update.run()
    }
  }

  private def newToken(user: String, issuedAt: Long): String = token(claims =
    _ ++ Map(
      "iat"   -> issuedAt.toString,
      "exp"   -> (issuedAt + 300).toString,
      "jti"   -> s"\"$user-$issuedAt\"",
      "sub"   -> s"\"$user\"",
      "scope" -> s"\"$Scopes\""
    )
  )

  private val proofHeader = base64(
    s"""{"typ":"dpop+jwt","alg":"ES256","jwk":${clientKey.toPublicJWK.toJSONString}}""".getBytes(
      UTF_8
    )
  )

  /**
    * As the one of the test kit, which reads the key again for each proof. That takes longer than a
    * proof is valid when there are this many.
    *
    * @param tokenHash
    *   the SHA-256 of the access token
    */
  private def newProof(
      tokenHash: String,
      method: String,
      path: String,
      nonce: Option[String],
      issuedAt: Long
  ): String = {
    val claims =
      s"""{"jti":"${UUID.randomUUID}","htm":"$method","htu":"https://api.example/v1${path.takeWhile(
          _ != '?'
        )}","iat":$issuedAt,"ath":"$tokenHash"${nonce.fold("")(value =>
          s""","nonce":"$value""""
        )}}"""
    val input     = s"$proofHeader.${base64(claims.getBytes(UTF_8))}"
    val signature = Signature.getInstance("SHA256withECDSAinP1363Format")
    signature.initSign(clientKey.toECPrivateKey)
    signature.update(input.getBytes(UTF_8))
    s"$input.${base64(signature.sign)}"
  }

  /**
    * One file for each thread of the sender. The requests in it are divided by a byte that no
    * request has.
    */
  private def signRequests(folder: Path, server: LimitedServer, count: Int): Task[Unit] =
    for {
      issuedAt   <- Clock.instant.map(_.getEpochSecond)
      tokens      = (1 to Users).map(n => newToken(userName(n), issuedAt))
      tokenHashes = tokens.map(sha256)
      firstToken <- ZIO.getOrFail(tokens.headOption)
      nonce      <- TestHttpClient
                 .send(
                   server.port,
                   "/me",
                   List(
                     "Authorization" -> s"DPoP $firstToken",
                     "DPoP"          -> newProof(sha256(firstToken), "GET", "/me", None, issuedAt)
                   )
                 )
                 .map(_.headers.get("dpop-nonce"))
      _ <-
        ZIO.foreachParDiscard(0 until SenderThreads)(sender =>
          ZIO.attemptBlocking {
            // The same order of pages and users in every run
            val random = scala.util.Random(sender)
            val writer = Files.newBufferedWriter(folder.resolve(s"requests-$sender"), UTF_8)
            try
              (1 to count / SenderThreads).foreach { _ =>
                val user =
                  if (random.nextInt(RequestsPerLargeUser) == 0) 1
                  else 2 + random.nextInt(Users - 1)
                val (method, path, body) =
                  if (random.nextInt(RequestsPerChange) == 0)
                    (
                      "POST",
                      "/budget/transactions",
                      s"""{"budgetAccountId":"${BenchData.sameId(
                          "account",
                          s"$user-1"
                        )}","kind":"expense","amountMinor":1234,"date":"2026-12-28","title":"Bench"}"""
                    )
                  else ("GET", pages(random.nextInt(pages.size)), "")
                val accessToken = tokens(user - 1)
                writer.write(
                  s"$method $path HTTP/1.1\r\nHost: 127.0.0.1\r\nAuthorization: DPoP $accessToken\r\n" +
                    s"DPoP: ${newProof(tokenHashes(user - 1), method, path, nonce, issuedAt)}\r\n" +
                    (if (body.isEmpty) "" else "Content-Type: application/json\r\n") +
                    s"Content-Length: ${body.length}\r\n\r\n$body\u0001"
                )
              }
            finally writer.close()
          }
        )
    } yield ()

  private def userName(n: Int): String = if (n == 1) BenchData.User else s"user$n"

  private val SenderScript =
    """local threads = {}
      |function setup(thread)
      |  thread:set("number", #threads)
      |  table.insert(threads, thread)
      |end
      |function init(args)
      |  requests, position, usedUp = {}, 0, 0
      |  ok, busy, other, lastOther, waiting = 0, 0, 0, 0, 0
      |  local file = io.open(args[1] .. "/requests-" .. number, "rb")
      |  for text in file:read("*a"):gmatch("([^\1]+)\1") do requests[#requests + 1] = text end
      |  file:close()
      |end
      |function request()
      |  position = position + 1
      |  if position > #requests then
      |    usedUp = 1
      |    wrk.thread:stop()
      |    return requests[#requests]
      |  end
      |  return requests[position]
      |end
      |-- Called before a connection sends again. After a 503 one of them waits as long as Retry-After says
      |function delay()
      |  if waiting == 0 then return 0 end
      |  waiting = waiting - 1
      |  return 1000
      |end
      |function response(status)
      |  if status < 300 then ok = ok + 1
      |  elseif status == 503 then busy, waiting = busy + 1, waiting + 1
      |  else other = other + 1; lastOther = status end
      |end
      |function done(summary, latency)
      |  local ok, busy, other, lastOther, usedUp = 0, 0, 0, 0, 0
      |  for _, thread in ipairs(threads) do
      |    ok = ok + thread:get("ok")
      |    busy = busy + thread:get("busy")
      |    other = other + thread:get("other")
      |    lastOther = math.max(lastOther, thread:get("lastOther"))
      |    usedUp = math.max(usedUp, thread:get("usedUp"))
      |  end
      |  local errors = summary.errors.connect + summary.errors.read + summary.errors.write + summary.errors.timeout
      |  print(string.format("RESULT %d %d %d %d %d %d %d %d %d", ok, busy, other, lastOther, errors, usedUp,
      |    latency:percentile(50), latency:percentile(99), summary.duration))
      |end
      |""".stripMargin

  private def cpuNanos: Long = ManagementFactory.getOperatingSystemMXBean match {
    case system: com.sun.management.OperatingSystemMXBean => system.getProcessCpuTime
    case _                                                => 0L
  }

  /**
    * How often the server refused, by the reason.
    */
  private def refusals(server: LimitedServer): Task[Map[String, Double]] =
    TestHttpClient
      .send(server.metricsPort, "/metrics", Nil)
      .map(
        _.body.linesIterator
          .filter(_.startsWith("requests_refused_total{"))
          .map { line =>
            val (name, value) = line.splitAt(line.indexOf("} ") + 1)
            name.stripPrefix("requests_refused_total") -> value.trim.takeWhile(_ != ' ').toDouble
          }
          .toMap
      )

  private val Header =
    " pool callers    ok/s   p50 ms   p99 ms       CPU ms/ok  CPUs     503  other"

  private def measure(
      folder: Path,
      server: LimitedServer,
      poolSize: PoolSize,
      callers: Int,
      seconds: Int
  ): Task[String] =
    for {
      _              <- signRequests(folder, server, seconds * RequestsPerSecond)
      refusalsBefore <- refusals(server)
      cpuBefore      <- ZIO.succeed(cpuNanos)
      output         <- ZIO.attemptBlocking(
                  Process(
                    Seq(
                      "wrk",
                      s"-t$SenderThreads",
                      s"-c$callers",
                      s"-d${seconds}s",
                      "--timeout",
                      "15s",
                      "-s",
                      folder.resolve("sender.lua").toString,
                      s"http://127.0.0.1:${server.port}",
                      "--",
                      folder.toString
                    )
                  ).!!
                )
      cpuAfter      <- ZIO.succeed(cpuNanos)
      refusalsAfter <- refusals(server)
      numbers       <- ZIO.getOrFail(
                   output.linesIterator
                     .find(_.startsWith("RESULT "))
                     .map(_.split(' ').drop(1).map(_.toLong).toList)
                 )
      line <- numbers match {
                case List(ok, busy, other, lastOther, errors, usedUp, p50, p99, duration) =>
                  val reasons = refusalsAfter.toList.flatMap { (reason, count) =>
                    val added = count - refusalsBefore.getOrElse(reason, 0.0)
                    Option.when(added > 0)(f"$reason $added%.0f")
                  }
                  val cpuMillis = (cpuAfter - cpuBefore) / 1e6
                  ZIO.succeed(
                    f"${poolSize: Int}%5d $callers%7d ${ok / (duration / 1e6)}%7.0f ${p50 / 1e3}%8.1f ${p99 / 1e3}%8.1f " +
                      f"${cpuMillis / ok.max(1)}%15.2f ${cpuMillis / (duration / 1e3)}%5.1f $busy%7d $other%6d" +
                      (if (other > 0) s" (such as $lastOther)" else "") +
                      (if (errors > 0) s" connection errors or timeouts: $errors" else "") +
                      (if (usedUp > 0) " ALL REQUESTS USED UP" else "") +
                      reasons.sorted.map("\n          " + _).mkString
                  )
                case _ => ZIO.fail(RuntimeException(output))
              }
    } yield line

  private def numbers(text: String): List[Int] = text.split(',').toList.map(_.toInt)

  def run: ZIO[ZIOAppArgs & Scope, Any, Unit] =
    for {
      arguments <- getArgs
      seconds    = arguments.headOption.fold(8)(_.toInt)
      poolSizes <- ZIO.foreach(numbers(arguments.lift(1).getOrElse("4,8,16")))(size =>
                     ZIO.fromEither(PoolSize.either(size))
                   )
      callers = numbers(arguments.lift(2).getOrElse("8,32,100,200,300"))
      limit  <- ZIO.fromEither(
                 ConcurrentRequestLimit.either(arguments.lift(3).fold(200)(_.toInt))
               )
      introspectionCacheTtl <-
        ZIO.fromEither(
          NonNegativeDuration.either(FiniteDuration(arguments.lift(4).fold(0L)(_.toLong), SECONDS))
        )
      folder <- ZIO.acquireRelease(ZIO.attemptBlocking(Files.createTempDirectory("limits")))(
                  deleteFolder
                )
      _            <- ZIO.attemptBlocking(Files.writeString(folder.resolve("sender.lua"), SenderScript))
      testDatabase <- TestDatabase.scoped()
      _            <- BenchData.insert(testDatabase)
      _            <- insertPortfolios(testDatabase)
      _            <-
        Console.printLine(
          s"MAX_CONCURRENT_REQUESTS=$limit, $seconds s for each line, ${java.lang.Runtime.getRuntime.availableProcessors} processors, " +
            s"heap of at most ${java.lang.Runtime.getRuntime.maxMemory / 1024 / 1024} MB"
        )
      _ <- Console.printLine(Header)
      _ <- ZIO.foreachDiscard(poolSizes.zipWithIndex)((poolSize, index) =>
             ZIO.scoped(
               LimitedServer
                 .start(testDatabase, poolSize, limit, introspectionCacheTtl)
                 .flatMap(server =>
                   // Java compiles the code that is used most while the first ones are answered
                   measure(folder, server, poolSize, 32, if (index == 0) 30 else 3) *>
                     ZIO.foreachDiscard(callers)(count =>
                       measure(folder, server, poolSize, count, seconds)
                         .flatMap(Console.printLine(_))
                     )
                 )
             )
           )
    } yield ()

  private def deleteFolder(folder: Path): UIO[Unit] =
    ZIO.attemptBlocking {
      Option(folder.toFile.listFiles).foreach(_.foreach { file =>
        val _ = file.delete()
      })
      Files.delete(folder)
    }
      // Only signed requests that are too old to be used again
      .ignoreLogged

}
