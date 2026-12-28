package moneystack.attachments

import zio.*

import moneystack.model.budget.AttachmentId

/**
  * Where the files are. Doing something twice has the same result as doing it once.
  */
trait AttachmentStorage {

  def store(attachmentId: AttachmentId, content: Chunk[Byte], mediaType: String): Task[Unit]

  /**
    * Fails when there is no such file.
    */
  def load(attachmentId: AttachmentId): Task[Chunk[Byte]]

  /**
    * Also succeeds when there is no such file.
    */
  def delete(attachmentId: AttachmentId): Task[Unit]

}
