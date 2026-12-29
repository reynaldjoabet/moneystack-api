package moneystack.model.error

import moneystack.model.budget.*

enum AttachmentError derives CanEqual {

  case AttachmentNotFound(id: AttachmentId)
  case TransactionNotFound(id: TransactionId)

  /**
    * Neither JPEG, PNG, WebP nor PDF.
    */
  case WrongMediaType
  case TooLarge

  /**
    * The transaction has as many files as it can, or the user as many bytes.
    */
  case TooManyAttachments

  /**
    * This server has no place for files.
    */
  case NotSetUp

  /**
    * The bucket doesn't answer.
    */
  case StorageUnavailable

}
