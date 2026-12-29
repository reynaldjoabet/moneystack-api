package moneystack.service.budget

import zio.*

import moneystack.client.banks.BankClient
import moneystack.model.budget.*

/**
  * What is needed to talk to the providers.
  *
  * @param pause
  *   between two looks for connections whose turn it is
  */
final case class BankAccess(
    cipher: BankTokenCipher,
    clients: BankProvider => BankClient,
    pause: Duration = 15.seconds
)
