package moneystack.model.budget

import moneystack.model.KeyedEnum

/**
  * What a file is, from its first bytes. Never from its name or from what the client says: a page
  * with a script could otherwise be stored as a picture.
  */
enum AttachmentMediaType(val key: String) derives CanEqual {

  case Jpeg extends AttachmentMediaType("image/jpeg")
  case Png  extends AttachmentMediaType("image/png")
  case WebP extends AttachmentMediaType("image/webp")
  case Pdf  extends AttachmentMediaType("application/pdf")

}

object AttachmentMediaType extends KeyedEnum[AttachmentMediaType] {

  def key(a: AttachmentMediaType) = a.key

  /**
    * None for anything else.
    */
  def of(content: Array[Byte]): Option[AttachmentMediaType] = {
    def has(text: String, at: Int = 0): Boolean =
      content.length >= at + text.length &&
        text.indices.forall(i => (content(at + i) & 0xff) == text.charAt(i).toInt)
    if (has("\u00ff\u00d8\u00ff")) Some(Jpeg)
    else if (has("\u0089PNG\r\n\u001a\n")) Some(Png)
    else if (has("RIFF") && has("WEBP", 8)) Some(WebP)
    else if (has("%PDF-")) Some(Pdf)
    else None
  }

}
