package moneystack.client.s3

import java.util.concurrent.TimeUnit.SECONDS

import zio.*
import zio.http.{Body, Client, Headers, Method, Request, URL}
import zio.stream.ZStream

import moneystack.attachments.{AttachmentStorage, StagedUpload}
import moneystack.model.budget.AttachmentId
import resourceserver.model.{ByteLimit, HttpsUrl, NonNegativeDuration}

/**
  * Files in a bucket, as `attachments/<id>`: whoever sees the bucket doesn't see whose they are.
  * Uploads and downloads stream directly without buffering the whole file in heap.
  */
final class S3AttachmentStorage(
    client: Client,
    timeout: NonNegativeDuration,
    maxBytes: ByteLimit,
    s3Config: S3Config
) extends AttachmentStorage {

  import S3AttachmentStorage.*

  private val s3RequestSigner = S3RequestSigner(s3Config)
  private val callTimeout     = Duration.fromScala(timeout)

  def store(attachmentId: AttachmentId, upload: StagedUpload, mediaType: String): Task[Unit] = {
    val body = Body.fromStream(ZStream.fromPath(upload.path, StreamChunkBytes), upload.sizeBytes)
    ZIO.scoped {
      send(
        Method.PUT,
        "PUT",
        attachmentId,
        upload.sha256Hex,
        body,
        Map("content-type" -> mediaType)
      ).flatMap { response =>
        val status = response.status.code
        // Drain response body so Netty can reuse the pooled connection
        response.body.asStream.take(ErrorDrainBytes).runDrain.ignore *>
          ZIO.fail(S3Failure("PUT", status)).unless(status == 200 || status == 204).unit
      }
    }
  }

  def load(attachmentId: AttachmentId): Task[ZStream[Any, Throwable, Byte]] =
    Scope.make.flatMap { streamScope =>
      send(Method.GET, "GET", attachmentId, EmptySha256, Body.empty)
        .provideSomeEnvironment[Any](_.add(streamScope))
        .onError(_ => streamScope.close(Exit.unit))
        .flatMap { response =>
          val status = response.status.code
          if (status == 200)
            ZIO.succeed(
              response.body.asStream
                .take(maxBytes.toLong)
                .ensuring(streamScope.close(Exit.unit))
            )
          else
            response.body.asStream.take(ErrorDrainBytes).runDrain.ignore *>
              streamScope.close(Exit.unit) *>
              ZIO.fail(S3Failure("GET", status))
        }
    }

  def delete(attachmentId: AttachmentId): Task[Unit] =
    ZIO.scoped {
      send(Method.DELETE, "DELETE", attachmentId, EmptySha256, Body.empty).flatMap { response =>
        val status = response.status.code
        response.body.asStream.take(ErrorDrainBytes).runDrain.ignore *>
          ZIO.fail(S3Failure("DELETE", status)).unless(Set(200, 204, 404)(status)).unit
      }
    }

  private def send(
      httpMethod: Method,
      methodName: String,
      attachmentId: AttachmentId,
      contentHash: String,
      body: Body,
      extraHeaders: Map[String, String] = Map.empty
  ): RIO[Scope, zio.http.Response] = {
    val url = HttpsUrl.assume(
      s"${s3Config.endpoint}/${s3Config.bucket}/attachments/${attachmentId.value}"
    )
    for {
      target <- ZIO.fromEither(URL.decode(url)).mapError(S3Failure(methodName, _))
      now    <- Clock.instant
      headers = s3RequestSigner
                  .headersWithHash(methodName, url, contentHash, now, extraHeaders)
                  .foldLeft(Headers.empty) { case (all, (name, value)) =>
                    all.addHeader(name, value)
                  }
      request   = Request(method = httpMethod, url = target, headers = headers, body = body)
      response <- client(request)
                    .mapError(S3Failure(methodName, _))
                    .disconnect
                    .timeoutFail(S3Failure(methodName, "timed out"))(callTimeout)
    } yield response
  }

}

object S3AttachmentStorage {

  final class S3Failure(method: String, reason: Any)
      extends RuntimeException(s"$method was refused or not answered by the bucket: $reason")

  // SHA-256 of an empty payload
  private val EmptySha256 = "e3b0c44298fc1c149afbf4c8996fb92427ae41e4649b934ca495991b7852b855"

  private val StreamChunkBytes = 64 * 1024
  private val ErrorDrainBytes  = 4096L

  // 10 MB in this time are 3 MBit/s
  private val Timeout = NonNegativeDuration(30, SECONDS)

  /**
    * @param client
    *   from [[resourceserver.infra.HttpClient.verifying]]
    */
  def withLimits(client: Client, s3Config: S3Config, maxBytes: ByteLimit): S3AttachmentStorage =
    S3AttachmentStorage(client, Timeout, maxBytes, s3Config)

}
