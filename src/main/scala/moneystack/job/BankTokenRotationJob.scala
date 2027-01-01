package moneystack.job

import zio.*

import moneystack.config.BankSyncConfig
import moneystack.model.budget.BankConnectionId
import moneystack.repository.budget.BankConnectionRepository
import moneystack.repository.UserDatabase
import moneystack.service.budget.BankTokenCipher
import resourceserver.infra.PostgresDatabase

/**
  * Run after every writer has switched to the new key, before retiring the old key.
  */
object BankTokenRotationJob extends JobApp(BankSyncConfig.config) {

  def work(config: BankSyncConfig): RIO[Scope, Unit] =
    for {
      database     <- PostgresDatabase.scoped(config.database)
      userDatabase <- UserDatabase.make(database)
      repository    = BankConnectionRepository(userDatabase)
      _            <- rotate(repository, BankTokenCipher(config.bankTokenKeys))
      _            <- ZIO.logInfo("All stored bank tokens are readable with the active key")
    } yield ()

  private[moneystack] def rotate(
      repository: BankConnectionRepository,
      cipher: BankTokenCipher
  ): Task[Unit] = {
    def scan(after: Option[BankConnectionId], verify: Boolean): Task[Unit] =
      repository.tokenBatch(after).flatMap {
        case Nil   => ZIO.unit
        case batch =>
          ZIO.foreachDiscard(batch) { case (id, encrypted) =>
            cipher.decryptCheckingKey(id, encrypted) match {
              case Some((_, false))                => ZIO.unit
              case Some((tokens, true)) if !verify =>
                cipher
                  .encrypt(id, tokens)
                  .flatMap(repository.updateEncryptedTokens(id, encrypted, _))
              case _ =>
                ZIO.fail(
                  new IllegalStateException(
                    s"Bank connection ${id.value} could not be verified. Keep both keys configured."
                  )
                )
            }
          } *> scan(Some(batch.last._1), verify)
      }

    scan(None, false) *> scan(None, true)
  }

}
