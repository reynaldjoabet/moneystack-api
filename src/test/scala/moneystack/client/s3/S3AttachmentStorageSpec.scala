package moneystack.client.s3

import java.util.concurrent.ConcurrentLinkedQueue
import java.util.concurrent.TimeUnit.SECONDS
import java.util.UUID

import zio.*
import zio.http.Client
import zio.test.*

import moneystack.attachments.StagedUpload
import moneystack.model.budget.AttachmentId
import resourceserver.infra.CommonHttpClient
import resourceserver.model.{ByteLimit, HttpsUrl, PositiveDuration}
import resourceserver.testkit.TestHttpsServer
import resourceserver.testkit.TestHttpsServer.{Answer, Received}

/**
  * What is asked of a bucket, and what is made of its answers. The signature itself is in
  * [[S3RequestSignerSuite]].
  */
object S3AttachmentStorageSpec extends ZIOSpecDefault {

  private val attachmentId = AttachmentId(UUID.randomUUID())

  private def connected(status: Int, body: String = "") =
    for {
      received        <- ZIO.succeed(ConcurrentLinkedQueue[Received]())
      testHttpsServer <- TestHttpsServer.start() { got =>
                           val _ = received.add(got)
                           Some(Answer(status, body))
                         }
      client <- CommonHttpClient.verifying(testHttpsServer.trust).build
    } yield (
      S3AttachmentStorage(
        client.get[Client],
        PositiveDuration(5, SECONDS),
        ByteLimit(1000),
        S3Config(
          HttpsUrl.assume(testHttpsServer.url("")),
          BucketName("receipts"),
          S3Region("auto"),
          S3AccessKeyId("AKID"),
          Config.Secret("hidden")
        )
      ),
      received
    )

  def spec = suite("S3AttachmentStorage")(
    test("stores, loads and deletes under the id, signed, and never sends the secret") {
      for {
        (storage, received) <- connected(200, "content")
        _                   <- ZIO.scoped(
               StagedUpload
                 .fromChunk(Chunk.fromArray("%PDF-1".getBytes))
                 .flatMap(storage.store(attachmentId, _, "application/pdf"))
             )
        content <- storage.load(attachmentId).flatMap(_.runCollect)
        _       <- storage.delete(attachmentId)
        got      = received.toArray(Array.empty[Received]).toList
      } yield assertTrue(
        got.map(_.method) == List("PUT", "GET", "DELETE"),
        got.map(_.path).distinct == List(s"/receipts/attachments/${attachmentId.value}"),
        got.map(_.body) == List("%PDF-1", "", ""),
        got.headOption.map(_.contentType).contains("application/pdf"),
        got.forall(_.headers("authorization").startsWith("AWS4-HMAC-SHA256 Credential=AKID/")),
        !got.toString.contains("hidden"),
        String(content.toArray) == "content"
      )
    },
    test(
      "a refusal fails without what the bucket said, but a file that is gone already is deleted"
    ) {
      for {
        (refusing, _) <- connected(403, "<Key>private</Key>")
        failures      <- ZIO.foreach(
                      List(
                        ZIO.scoped(
                          StagedUpload
                            .fromChunk(Chunk(1.toByte))
                            .flatMap(refusing.store(attachmentId, _, "image/png"))
                        ),
                        refusing.load(attachmentId),
                        refusing.delete(attachmentId)
                      )
                    )(_.flip)
        (empty, _) <- connected(404)
        loaded     <- empty.load(attachmentId).either
        deleted    <- empty.delete(attachmentId).either
      } yield assertTrue(
        failures.forall(failure => failure.toString.contains("403")),
        failures.forall(failure => !failure.toString.contains("private")),
        loaded.isLeft,
        deleted.isRight
      )
    }
  ) @@ TestAspect.withLiveClock

}
