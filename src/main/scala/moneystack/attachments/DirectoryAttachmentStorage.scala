package moneystack.attachments

import java.nio.file.{Files, Path, StandardCopyOption}

import zio.*

import moneystack.model.budget.AttachmentId

/**
  * Files in a folder, for development or for a single server with a disk of its own. Several
  * servers need a disk that they share.
  */
final class DirectoryAttachmentStorage(directory: Path) extends AttachmentStorage {

  // An id has no characters that lead to another folder
  private def file(attachmentId: AttachmentId): Path =
    directory.resolve(attachmentId.value.toString)

  def store(attachmentId: AttachmentId, content: Chunk[Byte], mediaType: String): Task[Unit] =
    ZIO.attemptBlocking {
      // Never half a file under its name
      val part = Files.createTempFile(directory, "upload", ".part")
      try {
        val _ = Files.write(part, content.toArray)
        val _ = Files.move(part, file(attachmentId), StandardCopyOption.ATOMIC_MOVE)
      } finally { val _ = Files.deleteIfExists(part) }
    }

  def load(attachmentId: AttachmentId): Task[Chunk[Byte]] =
    ZIO.attemptBlocking(Chunk.fromArray(Files.readAllBytes(file(attachmentId))))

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
