package moneystack.service.budget

import zio.*

import moneystack.client.banks.BankTokens
import moneystack.model.budget.BankConnectionId
import moneystack.repository.budget.BankConnectionRepository

/**
  * Reads tokens from the database for the worker.
  */
private[budget] final class StoredBankTokens(
    bankConnectionRepository: BankConnectionRepository,
    bankTokenCipher: BankTokenCipher
) {

  /**
    * None when no key fits. Those that were encrypted with the previous key are stored again with
    * the active one.
    */
  def read(
      bankConnectionId: BankConnectionId,
      encrypted: Array[Byte]
  ): UIO[Option[BankTokens]] =
    bankTokenCipher.decryptCheckingKey(bankConnectionId, encrypted) match {
      case None                      => ZIO.none
      case Some((bankTokens, false)) => ZIO.some(bankTokens)
      case Some((bankTokens, true))  =>
        bankTokenCipher
          .encrypt(bankConnectionId, bankTokens)
          .flatMap(
            bankConnectionRepository.updateEncryptedTokens(bankConnectionId, encrypted, _)
          )
          .as(Some(bankTokens))
    }

}
