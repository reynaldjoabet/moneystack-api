package moneystack.repository.budget

import java.util.UUID

import zio.*
import zio.test.*

import moneystack.model.budget.{TransactionId, WalletId}
import moneystack.model.text.Title
import moneystack.testkit.TestApiServer
import resourceserver.infra.CommonDatabase
import resourceserver.testkit.TestDatabase

object TransactionRepositorySpec extends ZIOSpecDefault {

  def spec = suite("TransactionRepository")(
    test("a transaction deleted during a change of many stays deleted, and the rest is changed") {
      for {
        database <- TestDatabase.scoped()
        server   <- TestApiServer.start(Some(database))
        call      = (path: String, body: String) =>
                 server
                   .call("POST", path, "budget:write", body, "eve")
                   .map(reply =>
                     "\"id\":\"([^\"]+)\"".r
                       .findFirstMatchIn(reply.body)
                       .flatMap(found => Option(found.group(1)))
                       .getOrElse("")
                   )
        wallet <- call("/budget/wallets", """{"name":"W","kind":"checking","currency":"USD"}""")
        _      <-
          call(
            "/budget/transactions",
            s"""{"walletId":"$wallet","kind":"expense","amountMinor":1,"date":"2026-01-01","title":"Old"}"""
          )
        repository <- CommonDatabase.scoped(database.config).map(TransactionRepository(_))
        ids         = List(WalletId.assume(UUID.fromString(wallet)))
        stored     <- repository.forWallets(ids)
        changed     = stored.map(_.copy(title = Title("New")))
        gone        = changed.map(_.copy(id = TransactionId.assume(new UUID(0L, 0L))))
        _          <- repository.replaceAll(gone ++ changed)
        after      <- repository.forWallets(ids)
      } yield assertTrue(
        after.map(t => (t.id, t.title: String)) == stored.map(t => (t.id, "New")),
        after.size == 1
      )
    }
  ) @@ TestAspect.withLiveClock @@ TestAspect.withLiveRandom @@ TestAspect.timeout(1.minute)

}
