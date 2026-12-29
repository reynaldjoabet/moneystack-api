package moneystack.model.budget

import resourceserver.model.jose.Subject

/**
  * A connection whose turn it is, reserved for one server.
  *
  * @param reservation
  *   what this server finds only counts while no other one has reserved it since
  * @param accounts
  *   those that this round still has to load
  */
final case class DueBankConnection(
    id: BankConnectionId,
    reservation: Int,
    ownerId: Subject,
    provider: BankProvider,
    encryptedTokens: Array[Byte],
    accounts: List[DueBankAccount]
)
