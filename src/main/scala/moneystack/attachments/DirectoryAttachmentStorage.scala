package moneystack.attachments

import java.nio.file.{
  AtomicMoveNotSupportedException,
  Files,
  NoSuchFileException,
  Path,
  StandardCopyOption
}

import zio.*
import zio.stream.ZStream

import moneystack.model.budget.AttachmentId

/**
  * Files in a folder, for development or for a single server with a disk of its own. Several
  * servers need a disk that they share.
  */
final class DirectoryAttachmentStorage(directory: Path) extends AttachmentStorage {

  private val StreamChunkBytes = 64 * 1024

  // An id has no characters that lead to another folder
  private def file(attachmentId: AttachmentId): Path =
    directory.resolve(attachmentId.value.toString)

  def store(attachmentId: AttachmentId, upload: StagedUpload, mediaType: String): Task[Unit] =
    ZIO.attemptBlocking {
      // Stage inside `directory` so the final move is atomic even when /tmp is a different mount
      val part   = Files.createTempFile(directory, "upload", ".part")
      val target = file(attachmentId)
      try {
        val _ = Files.copy(upload.path, part, StandardCopyOption.REPLACE_EXISTING)
        try {
          val _ = Files.move(part, target, StandardCopyOption.ATOMIC_MOVE)
        } catch {
          case _: AtomicMoveNotSupportedException =>
            val _ = Files.move(part, target, StandardCopyOption.REPLACE_EXISTING)
        }
      } finally { val _ = Files.deleteIfExists(part) }
    }

  def load(attachmentId: AttachmentId): Task[ZStream[Any, Throwable, Byte]] =
    ZIO.attemptBlocking {
      val path = file(attachmentId)
      if (!Files.isRegularFile(path) || !Files.isReadable(path))
        throw NoSuchFileException(path.toString)
      ZStream.fromPath(path, StreamChunkBytes)
    }

  def delete(attachmentId: AttachmentId): Task[Unit] =
    ZIO.attemptBlocking(Files.deleteIfExists(file(attachmentId))).unit

}

object DirectoryAttachmentStorage {

  /**
    * Fails when the folder can't be made or written to.
    */
  def make(directory: Path): Task[DirectoryAttachmentStorage] =
    ZIO.attemptBlocking {
      val _ = Files.createDirectories(directory)
      if (!Files.isWritable(directory))
        throw IllegalStateException(s"The folder $directory can't be written to")
      DirectoryAttachmentStorage(directory)
    }

}
