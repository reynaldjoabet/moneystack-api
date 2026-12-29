package moneystack.model.budget

import java.time.Instant

/**
  * A file of a transaction.
  */
final case class Attachment(
    id: AttachmentId,
    transactionId: TransactionId,
    fileName: FileName,
    mediaType: AttachmentMediaType,
    sizeBytes: Int,
    createdAt: Instant
)
