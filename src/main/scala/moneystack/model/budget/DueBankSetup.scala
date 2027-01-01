package moneystack.model.budget

import resourceserver.model.jose.Subject

/**
  * A connection that has to be connected, or whose accounts have to be asked for, reserved for one
  * worker.
  *
  * @param reservation
  *   what this worker finds only counts while no other one has reserved it since, and the user has
  *   entered no other tokens
  * @param encryptedTokens
  *   those that the provider has taken. Not to be used while there are `waitingTokens`
  * @param waitingTokens
  *   those that the provider still has to take, encrypted
  * @param attempt
  *   1 for the first one
  */
final case class DueBankSetup(
    id: BankConnectionId,
    reservation: Int,
    ownerId: Subject,
    provider: BankProvider,
    encryptedTokens: Array[Byte],
    waitingTokens: Option[Array[Byte]],
    attempt: Int
)
