package moneystack.attachments

import zio.*
import zio.stream.ZStream

import moneystack.model.budget.AttachmentId

/**
  * Where the files are. Doing something twice has the same result as doing it once.
  */
trait AttachmentStorage {

  def store(attachmentId: AttachmentId, upload: StagedUpload, mediaType: String): Task[Unit]

  /**
    * Verifies the file is available and returns a stream of its bytes. Fails eagerly when the file
    * is missing or storage is unreachable.
    */
  def load(attachmentId: AttachmentId): Task[ZStream[Any, Throwable, Byte]]

  /**
    * Also succeeds when there is no such file.
    */
  def delete(attachmentId: AttachmentId): Task[Unit]

}
