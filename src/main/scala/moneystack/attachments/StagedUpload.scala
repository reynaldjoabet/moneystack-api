package moneystack.attachments

import java.nio.file.{Files, Path}
import java.security.MessageDigest
import java.util.HexFormat

import scala.jdk.CollectionConverters.*
import scala.util.Using

import zio.*
import zio.metrics.{Metric, MetricLabel}
import zio.stream.ZStream

import resourceserver.model.ByteLimit

/**
  * An uploaded file spooled to a temporary file on disk in a single streaming pass, with its exact
  * byte count, SHA-256 hex digest (for S3 Signature Version 4), and leading magic bytes.
  */
final case class StagedUpload(
    path: Path,
    sizeBytes: Long,
    sha256Hex: String,
    magicHeader: Array[Byte]
)

object StagedUpload {

  enum Error derives CanEqual {

    case TooLarge
    case Unreadable(cause: Throwable)

  }

  private def cleanupError(action: String, error: Throwable): UIO[Unit] =
    Metric
      .counterInt("attachments_storage_errors_total")
      .tagged(MetricLabel("action", action))
      .increment *>
      ZIO.logWarningCause(s"Staged upload failed during $action", Cause.fail(error))

  // Include abandoned files left by a previous container in the same emptyDir.
  val monitorDisk: ZIO[Scope, Nothing, Unit] =
    ZIO
      .attemptBlocking {
        val directory = Path.of(java.lang.System.getProperty("java.io.tmpdir"))
        Using.resource(Files.newDirectoryStream(directory, "moneystack-upload-*.part")) { paths =>
          paths
            .iterator()
            .asScala
            .map { path =>
              try Files.size(path)
              catch { case _: java.nio.file.NoSuchFileException => 0L }
            }
            .sum
        }
      }
      .flatMap(bytes => Metric.gauge("attachments_staged_bytes").set(bytes.toDouble))
      .catchAll(cleanupError("measure_temp", _))
      .repeat(Schedule.spaced(30.seconds))
      .forkScoped
      .unit

  private val HeaderBytes = 16

  /**
    * Streams `bytes` to a temporary file that is deleted when the scope closes. Fails with
    * [[Error.TooLarge]] as soon as more than `maxBytes` arrive, without buffering the whole file in
    * memory.
    */
  def fromStream(
      bytes: ZStream[Any, Throwable, Byte],
      maxBytes: ByteLimit
  ): ZIO[Scope, Error, StagedUpload] =
    for {
      tempFile <- ZIO
                    .acquireRelease(
                      ZIO.attemptBlocking(Files.createTempFile("moneystack-upload-", ".part"))
                    )(path =>
                      ZIO
                        .attemptBlocking(Files.deleteIfExists(path))
                        .unit
                        .catchAll(cleanupError("delete_temp", _))
                    )
                    .mapError(Error.Unreadable(_))
      result <- ZIO
                  .acquireReleaseWith(ZIO.attemptBlocking(Files.newOutputStream(tempFile)))(out =>
                    ZIO.attemptBlocking(out.close()).catchAll(cleanupError("close_temp", _))
                  ) { out =>
                    val digest    = MessageDigest.getInstance("SHA-256")
                    val header    = new Array[Byte](HeaderBytes)
                    var headerLen = 0
                    var total     = 0L
                    bytes.chunks
                      .runForeach { chunk =>
                        val arr = chunk.toArray
                        total += arr.length.toLong
                        if (total > maxBytes.toLong)
                          ZIO.fail(new TooLargeException)
                        else
                          ZIO.attemptBlocking {
                            if (headerLen < HeaderBytes) {
                              val take = math.min(HeaderBytes - headerLen, arr.length)
                              java.lang.System.arraycopy(arr, 0, header, headerLen, take)
                              headerLen += take
                            }
                            digest.update(arr)
                            out.write(arr)
                          }
                      }
                      .tap(_ =>
                        ZIO.attemptBlocking(out.close()).tapError(cleanupError("close_temp", _))
                      )
                      .map { _ =>
                        val hex = HexFormat.of.formatHex(digest.digest())
                        StagedUpload(tempFile, total, hex, header.take(headerLen))
                      }
                  }
                  .mapError {
                    case _: TooLargeException => Error.TooLarge
                    case other                => Error.Unreadable(other)
                  }
    } yield result

  /**
    * Convenience helper for tests.
    */
  def fromChunk(content: Chunk[Byte]): RIO[Scope, StagedUpload] =
    fromStream(ZStream.fromChunk(content), ByteLimit.assume(math.max(1, content.size))).mapError {
      case Error.TooLarge          => IllegalStateException("Upload exceeded its own size")
      case Error.Unreadable(cause) => cause
    }

  private final class TooLargeException extends RuntimeException("Upload too large")

}
