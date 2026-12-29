package moneystack.client.s3

import java.util.concurrent.TimeUnit.SECONDS

import zio.*
import zio.http.{Body, Client, Headers}

import moneystack.attachments.AttachmentStorage
import moneystack.model.budget.AttachmentId
import resourceserver.infra.CommonHttpClient
import resourceserver.infra.CommonHttpClient.Answer
import resourceserver.model.{ByteLimit, HttpsUrl, PositiveDuration}

/**
  * Files in a bucket, as `attachments/<id>`: whoever sees the bucket doesn't see whose they are.
  */
final class S3AttachmentStorage(httpClient: CommonHttpClient, s3Config: S3Config)
    extends AttachmentStorage {

  import S3AttachmentStorage.*

  private val s3RequestSigner = S3RequestSigner(s3Config)

  def store(attachmentId: AttachmentId, content: Chunk[Byte], mediaType: String): Task[Unit] = {
    val bytes = content.toArray
    signed("PUT", attachmentId, bytes, Map("content-type" -> mediaType))((url, headers) =>
      httpClient.put(url, Body.fromArray(bytes), headers)
    )(Set(200)).unit
  }

  def load(attachmentId: AttachmentId): Task[Chunk[Byte]] =
    signed("GET", attachmentId, Array.empty)(httpClient.get)(Set(200)).map(_.body)

  def delete(attachmentId: AttachmentId): Task[Unit] =
    signed("DELETE", attachmentId, Array.empty)(httpClient.delete)(Set(200, 204, 404)).unit

  private def signed(
      method: String,
      attachmentId: AttachmentId,
      content: Array[Byte],
      headers: Map[String, String] = Map.empty
  )(send: (HttpsUrl, Headers) => IO[CommonHttpClient.Failure, Answer])(
      good: Set[Int]
  ): Task[Answer] = {
    val url = HttpsUrl.assume(
      s"${s3Config.endpoint}/${s3Config.bucket}/attachments/${attachmentId.value}"
    )
    Clock.instant.flatMap(now =>
      send(
        url,
        s3RequestSigner
          .headers(method, url, content, now, headers)
          .foldLeft(Headers.empty) { case (all, (name, value)) => all.addHeader(name, value) }
      )
        .mapError(S3Failure(method, _))
        // Not the body: it can name the key
        .filterOrElseWith(answer => good(answer.status))(answer =>
          ZIO.fail(S3Failure(method, answer.status))
        )
    )
  }

}

object S3AttachmentStorage {

  final class S3Failure(method: String, reason: Any)
      extends RuntimeException(s"$method was refused or not answered by the bucket: $reason")

  // 10 MB in this time are 3 MBit/s
  private val Timeout = PositiveDuration(30, SECONDS)

  /**
    * @param client
    *   from [[CommonHttpClient.verifying]]
    */
  def withLimits(client: Client, s3Config: S3Config, maxBytes: ByteLimit): S3AttachmentStorage =
    S3AttachmentStorage(CommonHttpClient(client, Timeout, maxBytes), s3Config)

}
