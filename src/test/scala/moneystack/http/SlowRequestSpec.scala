package moneystack.http

import zio.*
import zio.test.*

import moneystack.attachments.{AttachmentStorage, StagedUpload}
import moneystack.model.budget.AttachmentId
import moneystack.testkit.{TestApiServer, TestAttachmentStorage, TestBankAccess, TestUser}
import resourceserver.testkit.TestDatabase
import resourceserver.testkit.TestHttpClient.Reply

/**
  * The routes that wait for a bucket or a bank have more time than the 10 seconds of the others.
  */
object SlowRequestSpec extends ZIOSpecDefault {

  // Longer than the usual time limit of the server
  private val Delay = 11.seconds

  private final class SlowStorage(storage: AttachmentStorage, isSlow: Ref[Boolean])
      extends AttachmentStorage {

    private val delay = ZIO.sleep(Delay).whenZIO(isSlow.get)

    def store(attachmentId: AttachmentId, upload: StagedUpload, mediaType: String) =
      delay *> storage.store(attachmentId, upload, mediaType)

    def load(attachmentId: AttachmentId) = delay *> storage.load(attachmentId)

    def delete(attachmentId: AttachmentId) = delay *> storage.delete(attachmentId)

  }

  private def id(reply: Reply): String =
    """"id":"([^"]+)"""".r
      .findFirstMatchIn(reply.body)
      .flatMap(found => Option(found.group(1)))
      .getOrElse("")

  def spec = suite("slow requests")(
    test("files and banks can take longer than 10 seconds, and ordinary requests can't") {
      for {
        database <- TestDatabase.scoped()
        folder   <- TestAttachmentStorage.scoped
        isSlow   <- Ref.make(false)
        banks    <- TestBankAccess.make
        server   <- TestApiServer.start(
                    Some(database),
                    attachmentStorage = Some(SlowStorage(folder, isSlow)),
                    bankAccess = Some(banks.slow(Delay, Duration.Zero))
                  )
        anna     = TestUser(server, "anna", "budget:read budget:write")
        account <- anna(
                     "POST",
                     "/budget/accounts",
                     """{"name":"A","kind":"cash","currency":"USD"}"""
                   ).map(id)
        transaction <-
          anna(
            "POST",
            "/budget/transactions",
            s"""{"budgetAccountId":"$account","kind":"expense","amountMinor":5,"date":"2026-01-05","title":"T"}"""
          ).map(id)
        files     = s"/budget/transactions/$transaction/attachments"
        first    <- anna("POST", files, "%PDF-1.7 first").map(id)
        second   <- anna("POST", files, "%PDF-1.7 second").map(id)
        _        <- isSlow.set(true)
        statuses <- ZIO.foreachPar(
                      List(
                        ("POST", files, "%PDF-1.7 third"),
                        ("GET", s"/budget/attachments/$first", ""),
                        (
                          "POST",
                          "/budget/bank-connections",
                          """{"provider":"simplefin","token":"a"}"""
                        ),
                        ("DELETE", s"/budget/attachments/$second", "")
                      )
                    )((method, path, body) => anna(method, path, body).map(_.status))
      } yield assertTrue(statuses == List(201, 200, 201, 503))
    }
  ) @@ TestAspect.timeout(1.minute) @@ TestAspect.withLiveClock @@ TestAspect.silentLogging

}
