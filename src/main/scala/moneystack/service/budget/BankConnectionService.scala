package moneystack.service.budget

import java.time.{Instant, ZoneOffset}
import java.util.UUID

import zio.*

import moneystack.client.banks.BankTokens
import moneystack.http.request.budget.LinkBankAccountRequest
import moneystack.model.budget.*
import moneystack.model.error.BankConnectionError
import moneystack.model.Title
import moneystack.repository.budget.BankConnectionRepository
import resourceserver.model.jose.Subject

/**
  * What users do with their connections to banks. Nothing here calls a provider: that is the work
  * of [[BankSetupService]] and [[BankSyncService]] in the worker.
  *
  * @param bankTokenCipher
  *   None when this server has no key for the tokens
  */
final class BankConnectionService(
    bankConnectionRepository: BankConnectionRepository,
    bankTokenCipher: Option[BankTokenCipher]
) {

  import BankConnectionService.*

  def list(owner: Subject): UIO[List[BankConnectionView]] = bankConnectionRepository.list(owner)

  /**
    * Stores the tokens. The worker shows them to the provider a moment later.
    */
  def connect(
      owner: Subject,
      provider: BankProvider,
      name: Option[Title],
      bankTokens: BankTokens
  ): IO[BankConnectionError, BankConnectionView] =
    for {
      cipher         <- cipherOrFail
      id             <- ZIO.succeed(BankConnectionId(UUID.randomUUID()))
      encrypted      <- cipher.encrypt(id, bankTokens)
      now            <- Clock.instant
      bankConnection <-
        bankConnectionRepository
          .create(owner, id, provider, name.getOrElse(defaultName(provider)), encrypted, now)
          .someOrFail(BankConnectionError.TooManyBankConnections)
    } yield BankConnectionView(bankConnection, Nil)

  /**
    * New tokens for a connection whose old ones don't work any more.
    */
  def replaceTokens(
      owner: Subject,
      bankConnectionId: BankConnectionId,
      bankTokens: BankTokens
  ): IO[BankConnectionError, BankConnectionView] =
    for {
      cipher    <- cipherOrFail
      encrypted <- cipher.encrypt(bankConnectionId, bankTokens)
      now       <- Clock.instant
      replaced  <- bankConnectionRepository.replaceTokens(owner, bankConnectionId, encrypted, now)
      _         <- notFound(bankConnectionId).unless(replaced)
      view      <- found(owner, bankConnectionId)
    } yield view

  /**
    * Has the provider asked which accounts there are, and for their balances.
    */
  def refresh(
      owner: Subject,
      bankConnectionId: BankConnectionId
  ): IO[BankConnectionError, BankConnectionView] =
    for {
      _         <- cipherOrFail
      _         <- storedProvider(owner, bankConnectionId)
      now       <- Clock.instant
      requested <- bankConnectionRepository.requestAccounts(owner, bankConnectionId, now)
      _         <- ZIO.fail(BankConnectionError.NewTokensNeeded).unless(requested)
      view      <- found(owner, bankConnectionId)
    } yield view

  /**
    * Chooses where the transactions of a bank account go.
    */
  def link(
      owner: Subject,
      bankConnectionId: BankConnectionId,
      connectedBankAccountId: ConnectedBankAccountId,
      linkBankAccountRequest: LinkBankAccountRequest
  ): IO[BankConnectionError, BankConnectionView] =
    for {
      _        <- cipherOrFail
      provider <- storedProvider(owner, bankConnectionId)
      now      <- Clock.instant
      today     = now.atZone(ZoneOffset.UTC).toLocalDate
      since     = linkBankAccountRequest.since
                .filter(_.isAfter(today.minusDays(OldestDays)))
                .getOrElse(
                  if (linkBankAccountRequest.since.isDefined) today.minusDays(OldestDays)
                  else today.minusDays(FirstDays)
                )
      _ <- bankConnectionRepository.link(
             owner,
             bankConnectionId,
             connectedBankAccountId,
             linkBankAccountRequest.budgetAccountId,
             since,
             Ordering[Instant].min(BankSyncService.startOf(since), now),
             now.plus(provider.pause)
           )
      view <- found(owner, bankConnectionId)
    } yield view

  def delete(owner: Subject, bankConnectionId: BankConnectionId): IO[BankConnectionError, Unit] =
    bankConnectionRepository
      .delete(owner, bankConnectionId)
      .flatMap(deleted => notFound(bankConnectionId).unless(deleted).unit)

  /**
    * Loads what is new soon, without waiting for the usual time.
    */
  def requestSync(
      owner: Subject,
      bankConnectionId: BankConnectionId
  ): IO[BankConnectionError, Unit] =
    for {
      _         <- cipherOrFail
      _         <- storedProvider(owner, bankConnectionId)
      now       <- Clock.instant
      requested <- bankConnectionRepository.requestSync(owner, bankConnectionId, now)
      _         <- ZIO.fail(BankConnectionError.SyncedJustNow).unless(requested)
    } yield ()

  private val cipherOrFail: IO[BankConnectionError, BankTokenCipher] =
    ZIO.fromOption(bankTokenCipher).orElseFail(BankConnectionError.NotSetUp)

  private def storedProvider(
      owner: Subject,
      bankConnectionId: BankConnectionId
  ): IO[BankConnectionError, BankProvider] =
    bankConnectionRepository
      .provider(owner, bankConnectionId)
      .someOrElseZIO(notFound(bankConnectionId))

  private def found(
      owner: Subject,
      bankConnectionId: BankConnectionId
  ): IO[BankConnectionError, BankConnectionView] =
    bankConnectionRepository
      .list(owner)
      .map(_.find(_.bankConnection.id == bankConnectionId))
      .someOrElseZIO(notFound(bankConnectionId))

  private def notFound(bankConnectionId: BankConnectionId): IO[BankConnectionError, Nothing] =
    ZIO.fail(BankConnectionError.BankConnectionNotFound(bankConnectionId))

}

object BankConnectionService {

  // How far back the first time goes, and how far a user may choose
  private val FirstDays  = 180L
  private val OldestDays = 730L

  private def defaultName(provider: BankProvider): Title = provider match {
    case BankProvider.SimpleFin => Title("SimpleFIN")
    case BankProvider.LunchFlow => Title("Lunch Flow")
    case BankProvider.Monobank  => Title("Monobank")
    case BankProvider.Akahu     => Title("Akahu")
  }

  def layer(
      bankTokenCipher: Option[BankTokenCipher]
  ): URLayer[BankConnectionRepository, BankConnectionService] =
    ZLayer.fromFunction(BankConnectionService(_, bankTokenCipher))

}
