package moneystack.config

/**
  * The active key that encrypts bank tokens, and an optional previous key still accepted for
  * decryption during rotation.
  */
final case class BankTokenKeys(key: BankTokenKey, previousKey: Option[BankTokenKey] = None)
