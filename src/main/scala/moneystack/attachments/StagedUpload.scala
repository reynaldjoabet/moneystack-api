package moneystack.attachments

import java.io.OutputStream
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

    /**
      * The client broke off, or sent something that can't be read.
      */
    case Unreadable(cause: Throwable)

    /**
      * Our own disk failed, for example because it is full. Logged and counted already.
      */
    case DiskFailed(cause: Throwable)

  }

  private def cleanupError(action: String, error: Throwable): UIO[Unit] =
    Metric
      .counterInt("attachments_storage_errors_total")
      .tagged(MetricLabel("action", action))
      .increment *>
      ZIO.logWarningCause(s"Staged upload failed during $action", Cause.fail(error))

  private def onDisk[A](action: String)(work: => A): IO[Error, A] =
    ZIO
      .attemptBlocking(work)
      .tapError(cleanupError(action, _))
      .mapError(Error.DiskFailed(_))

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
  private val WriteBytes  = 64 * 1024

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
                      onDisk("create_temp")(Files.createTempFile("moneystack-upload-", ".part"))
                    )(path =>
                      ZIO
                        .attemptBlocking(Files.deleteIfExists(path))
                        .unit
                        .catchAll(cleanupError("delete_temp", _))
                    )
      result <- ZIO.uninterruptibleMask { restore =>
                  onDisk("open_temp")(Files.newOutputStream(tempFile)).flatMap { out =>
                    // A close failure after a successful write must reach the caller. On cancellation
                    // or a failed write, record any close error and preserve the original cause.
                    val close = onDisk("close_temp")(out.close())
                    restore(ZIO.suspendSucceed(write(bytes, maxBytes, tempFile, out))).exit
                      .flatMap {
                        case Exit.Success(upload) => close.as(upload)
                        case Exit.Failure(cause)  => close.ignore *> ZIO.refailCause(cause)
                      }
                  }
                }
    } yield result

  private def write(
      bytes: ZStream[Any, Throwable, Byte],
      maxBytes: ByteLimit,
      path: Path,
      out: OutputStream
  ): IO[Error, StagedUpload] = {
    val digest    = MessageDigest.getInstance("SHA-256")
    val header    = new Array[Byte](HeaderBytes)
    val buffer    = new Array[Byte](math.min(maxBytes.toInt, WriteBytes))
    var buffered  = 0
    var total     = 0L
    var headerLen = 0

    // The stream consumes chunks sequentially. Only switch to the blocking executor when
    // a write is due, even when the client sends many small chunks.
    def flush(): Unit = {
      if (headerLen < HeaderBytes) {
        val take = math.min(HeaderBytes - headerLen, buffered)
        java.lang.System.arraycopy(buffer, 0, header, headerLen, take)
        headerLen += take
      }
      digest.update(buffer, 0, buffered)
      out.write(buffer, 0, buffered)
      buffered = 0
    }

    bytes
      .mapError(Error.Unreadable(_))
      .runForeachChunk { chunk =>
        if (chunk.length > maxBytes.toLong - total) ZIO.fail(Error.TooLarge)
        else {
          total += chunk.length
          if (chunk.length < buffer.length - buffered) {
            buffered += chunk.copyToArray(buffer, buffered)
            ZIO.unit
          } else
            onDisk("write_temp") {
              var remaining = chunk
              while (remaining.nonEmpty) {
                val copied = remaining.copyToArray(buffer, buffered, buffer.length - buffered)
                buffered += copied
                if (buffered == buffer.length) flush()
                remaining = remaining.drop(copied)
              }
            }
        }
      }
      .flatMap { _ =>
        onDisk("write_temp")(flush()).when(buffered > 0).as {
          StagedUpload(path, total, HexFormat.of.formatHex(digest.digest()), header.take(headerLen))
        }
      }
  }

  /**
    * Convenience helper for tests.
    */
  def fromChunk(content: Chunk[Byte]): RIO[Scope, StagedUpload] =
    fromStream(ZStream.fromChunk(content), ByteLimit.assume(math.max(1, content.size))).mapError {
      case Error.TooLarge          => IllegalStateException("Upload exceeded its own size")
      case Error.Unreadable(cause) => cause
      case Error.DiskFailed(cause) => cause
    }

}
