package moneystack.http

import zio.*
import zio.test.*

import moneystack.testkit.TestApiServer
import resourceserver.testkit.TestHttpClient.Reply

/**
  * The routes with which users say where the prices of an asset come from.
  */
object PriceSourceSpec extends ZIOSpecDefault {

  private val Portfolio  = "portfolio:read portfolio:write"
  private val MarketData = "market-data:write"

  private def id(reply: Reply): String =
    """"id":"([^"]+)"""".r
      .findFirstMatchIn(reply.body)
      .flatMap(m => Option(m.group(1)))
      .getOrElse("")

  private def asset(symbol: String) =
    s"""{"symbol":"$symbol","name":"A","kind":"equity","currency":"USD"}"""

  private val yahoo = """{"provider":"yahoo","symbol":"AAPL"}"""

  def spec = suite("Price sources")(
    test("a user sets, replaces, reads and removes the source of an own asset") {
      for {
        server  <- TestApiServer.start()
        assetId <- server.call("POST", "/portfolio/assets", Portfolio, asset("A")).map(id)
        path     = s"/portfolio/own-assets/$assetId/price-source"
        read     = server.call("GET", s"/portfolio/assets/$assetId/price-source", Portfolio)
        before  <- read
        set     <- server.call("PUT", path, Portfolio, yahoo)
        changed <-
          server.call("PUT", path, Portfolio, """{"provider":"coingecko","symbol":"bitcoin"}""")
        found        <- read
        deleted      <- server.call("DELETE", path, Portfolio)
        deletedAgain <- server.call("DELETE", path, Portfolio)
        after        <- read
      } yield assertTrue(
        before.status == 404,
        set.status == 200,
        set.body.contains(""""provider":"yahoo""""),
        changed.status == 200,
        found.body.contains(""""providerSymbol":"bitcoin""""),
        deleted.status == 204,
        deletedAgain.status == 404,
        after.status == 404
      )
    },
    test("a shared asset needs the scope of market data, and an own one is not changed with it") {
      for {
        server   <- TestApiServer.start()
        sharedId <- server.call("POST", "/portfolio/shared-assets", MarketData, asset("S")).map(id)
        ownId    <- server.call("POST", "/portfolio/assets", Portfolio, asset("O")).map(id)
        path      = s"/portfolio/assets/$sharedId/price-source"
        user     <- server.call("PUT", path, Portfolio, yahoo)
        asOwn    <-
          server.call("PUT", s"/portfolio/own-assets/$sharedId/price-source", Portfolio, yahoo)
        program <- server.call("PUT", path, MarketData, yahoo)
        ofUser  <- server.call("PUT", s"/portfolio/assets/$ownId/price-source", MarketData, yahoo)
        seen    <- server.call("GET", path, Portfolio, user = "ben")
        removed <- server.call("DELETE", path, MarketData)
      } yield assertTrue(
        (user.status, asOwn.status, program.status, ofUser.status) == (403, 404, 200, 404),
        seen.status == 200,
        removed.status == 204
      )
    },
    test("refuses a day that is too early or in the future, and a symbol that leads elsewhere") {
      for {
        server  <- TestApiServer.start()
        assetId <- server.call("POST", "/portfolio/assets", Portfolio, asset("A")).map(id)
        answers <- ZIO.foreach(
                     List(
                       """{"provider":"yahoo","symbol":"A","since":"1999-01-01"}""",
                       """{"provider":"yahoo","symbol":"A","since":"2199-01-01"}""",
                       """{"provider":"yahoo","symbol":"../../v1/x"}""",
                       """{"provider":"other","symbol":"A"}"""
                     )
                   )(
                     server.call(
                       "PUT",
                       s"/portfolio/own-assets/$assetId/price-source",
                       Portfolio,
                       _
                     )
                   )
      } yield assertTrue(answers.map(_.status) == List(400, 400, 400, 400))
    },
    test("50 own assets have a source, also when many are set at once") {
      for {
        server   <- TestApiServer.start()
        assetIds <- ZIO.foreach((1 to 52).toList)(n =>
                      server.call("POST", "/portfolio/assets", Portfolio, asset(s"A$n")).map(id)
                    )
        answers <-
          ZIO
            .foreachPar(assetIds)(assetId =>
              server.call("PUT", s"/portfolio/own-assets/$assetId/price-source", Portfolio, yahoo)
            )
            .withParallelism(5)
        taken = assetIds.zip(answers).collectFirst {
                  case (assetId, reply) if reply.status == 200 => assetId
                }
        again <- server.call(
                   "PUT",
                   s"/portfolio/own-assets/${taken.getOrElse("")}/price-source",
                   Portfolio,
                   yahoo
                 )
      } yield assertTrue(
        answers.count(_.status == 200) == 50,
        answers.count(_.status == 409) == 2,
        again.status == 200
      )
    }
  ) @@ TestAspect.withLiveClock @@ TestAspect.silentLogging

}
