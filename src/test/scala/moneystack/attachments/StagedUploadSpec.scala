package moneystack.attachments

import java.nio.file.Files
import java.security.MessageDigest
import java.util.HexFormat

import zio.*
import zio.stream.ZStream
import zio.test.*

import resourceserver.model.ByteLimit

object StagedUploadSpec extends ZIOSpecDefault {

  private val Limit = ByteLimit(20)

  private def bytes(count: Int): Chunk[Byte] = Chunk.tabulate(count)(_.toByte)

  def spec = suite("StagedUpload")(
    test("keeps a file of exactly the limit, and deletes it when the scope closes") {
      val content = bytes(20)
      for {
        (upload, stored) <-
          ZIO.scoped(
            StagedUpload
              .fromStream(ZStream.fromChunks(content.take(7), content.drop(7)), Limit)
              .flatMap(upload =>
                ZIO
                  .attemptBlocking(Chunk.fromArray(Files.readAllBytes(upload.path)))
                  .map(upload -> _)
              )
          )
        left <- ZIO.attemptBlocking(Files.exists(upload.path))
        hash  = HexFormat.of.formatHex(
                 MessageDigest.getInstance("SHA-256").digest(content.toArray)
               )
      } yield assertTrue(
        stored == content,
        upload.sizeBytes == 20L,
        upload.sha256Hex == hash,
        Chunk.fromArray(upload.magicHeader) == content.take(16),
        !left
      )
    },
    test("keeps the exact bytes and digest across partial, full and oversized chunks") {
      val content = bytes(3 * 65536 + 39)
      val stream  = ZStream.fromChunks(content.take(3), content.slice(3, 65538), content.drop(65538))
      for {
        upload <- StagedUpload.fromStream(stream, ByteLimit.assume(content.size))
        stored <- ZIO.attemptBlocking(Chunk.fromArray(Files.readAllBytes(upload.path)))
        hash    = HexFormat.of.formatHex(MessageDigest.getInstance("SHA-256").digest(content.toArray))
      } yield assertTrue(
        stored == content,
        upload.sha256Hex == hash,
        upload.sizeBytes == content.size.toLong,
        Chunk.fromArray(upload.magicHeader) == content.take(16)
      )
    },
    test("interruption while waiting for input releases the stream") {
      for {
        waiting  <- Promise.make[Nothing, Unit]
        released <- Promise.make[Nothing, Unit]
        stream    =
          (ZStream.fromChunk(bytes(5)) ++
            ZStream.fromZIO(waiting.succeed(()) *> ZIO.never)).ensuring(released.succeed(()).unit)
        fiber  <- ZIO.scoped(StagedUpload.fromStream(stream, Limit)).fork
        _      <- waiting.await
        exit   <- fiber.interrupt
        closed <- released.isDone
      } yield assertTrue(exit.isInterrupted, closed)
    },
    test("refuses one byte more, and reads nothing after that") {
      for {
        readOn <- Ref.make(false)
        stream  = ZStream.fromChunks(bytes(20), bytes(1)) ++
                   ZStream.fromZIO(readOn.set(true).as(0.toByte))
        error <- ZIO.scoped(StagedUpload.fromStream(stream, Limit)).flip
        read  <- readOn.get
      } yield assertTrue(error.isInstanceOf[StagedUpload.Error.TooLarge.type], !read)
    },
    test("a client that breaks off is not a failure of our disk") {
      val stream = ZStream.fromChunk(bytes(5)) ++ ZStream.fail(RuntimeException("gone"))
      ZIO
        .scoped(StagedUpload.fromStream(stream, Limit))
        .flip
        .map(error => assertTrue(error.isInstanceOf[StagedUpload.Error.Unreadable]))
    }
  )

}
