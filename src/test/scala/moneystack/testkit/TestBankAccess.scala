package moneystack.testkit

import java.time.Instant

import zio.*

import moneystack.client.banks.{
  AccountStatement,
  BankClient,
  BankStatements,
  BankTokens,
  ConnectedProvider,
  WantedAccount
}
import moneystack.config.BankTokenKey
import moneystack.model.budget.*
import moneystack.model.money.CurrencyCode
import moneystack.model.Title
import moneystack.repository.budget.BankConnectionRepository
import moneystack.repository.UserDatabase
import moneystack.service.budget.{BankAccess, BankSetupService, BankTokenCipher}
import resourceserver.testkit.TestDatabase

/**
  * Providers that answer what a test says, and remember what they were asked.
  */
final class TestBankAccess private (
    answer: Ref[TestBankAccess.Answer],
    askedFor: Ref[List[List[WantedAccount]]],
    claimedTokens: Ref[List[String]],
    beforeClaim: Ref[UIO[Any]],
    withoutAccounts: Ref[Boolean]
) {

  import TestBankAccess.*

  def answerWith(next: Answer): UIO[Unit] = answer.set(next)

  /**
    * The accounts of each request, the last one last.
    */
  val asked: UIO[List[List[WantedAccount]]] = askedFor.get.map(_.reverse)

  /**
    * The tokens that were shown to the provider, the last ones last.
    */
  val claimed: UIO[List[String]] = claimedTokens.get.map(_.reverse)

  /**
    * What happens while the provider looks at tokens.
    */
  def holdClaims(work: UIO[Any]): UIO[Unit] = beforeClaim.set(work)

  def accountsFail(fail: Boolean): UIO[Unit] = withoutAccounts.set(fail)

  val bankAccess: BankAccess = BankAccess(
    cipher,
    _ =>
      new BankClient {
        val pause: Duration = 1.minute

        // As SimpleFIN: what is kept is not what the user has
        def connect(bankTokens: BankTokens) =
          claimedTokens.update(bankTokens.token :: _) *> beforeClaim.get.flatten *>
            (bankTokens.token match {
              case "wrong" => ZIO.fail(BankClient.Failure.TokensRefused)
              case "away"  => ZIO.fail(BankClient.Failure.Refused(503))
              case token   =>
                ZIO.succeed(
                  ConnectedProvider(
                    BankTokens.either(s"kept-$token", None).getOrElse(bankTokens),
                    None
                  )
                )
            })

        def accounts(bankTokens: BankTokens) =
          ZIO
            .fail(BankClient.Failure.Refused(503))
            .whenZIO(withoutAccounts.get)
            .as(providerAccounts)

        def transactions(
            bankTokens: BankTokens,
            wanted: List[WantedAccount],
            now: Instant
        ) = askedFor.update(wanted :: _) *> answer.get.flatMap(_(bankTokens, wanted, now))
      },
    // The tests say when
    pause = 1.day
  )

  /**
    * As the worker does, for everything that a user has just asked for.
    */
  def setup(testDatabase: TestDatabase): Task[Unit] =
    ZIO.scoped(
      TestJobDatabase.on(testDatabase, "_bank_sync").flatMap(UserDatabase.make).flatMap(setup(_))
    )

  /**
    * @param worker
    *   with the user of the worker
    */
  def setup(worker: UserDatabase): UIO[Unit] =
    ZIO.scoped(
      BankSetupService
        .scoped(BankConnectionRepository(worker), bankAccess)
        .flatMap(_.setupDue.repeatWhile(_ > 0))
        .unit
    )

}

object TestBankAccess {

  type Answer = (
      BankTokens,
      List[WantedAccount],
      Instant
  ) => IO[BankClient.Failure, BankStatements]

  val providerAccounts: List[ProviderAccount] = List(
    ProviderAccount(
      ProviderAccountId("checking"),
      Title("Checking"),
      Some(Title("My Bank")),
      CurrencyCode.USD,
      Some(12345L)
    ),
    ProviderAccount(ProviderAccountId("savings"), Title("Savings"), None, CurrencyCode.USD, None),
    ProviderAccount(ProviderAccountId("euro"), Title("Euro"), None, CurrencyCode.EUR, None)
  )

  val cipher: BankTokenCipher =
    BankTokenKey
      .either(java.util.Base64.getEncoder.encodeToString(Array.tabulate(32)(n => (n * 7).toByte)))
      .fold(problem => throw IllegalStateException(problem), BankTokenCipher(_))

  /**
    * The same transactions for every account, and everything until now.
    */
  def all(transactions: ProviderTransaction*): Answer = (_, wanted, now) =>
    ZIO.succeed(
      BankStatements(
        wanted.map(account => AccountStatement(account.id, transactions.toList, now))
      )
    )

  val make: UIO[TestBankAccess] =
    for {
      answer          <- Ref.make(all())
      askedFor        <- Ref.make(List.empty[List[WantedAccount]])
      claimedTokens   <- Ref.make(List.empty[String])
      beforeClaim     <- Ref.make[UIO[Any]](ZIO.unit)
      withoutAccounts <- Ref.make(false)
    } yield new TestBankAccess(answer, askedFor, claimedTokens, beforeClaim, withoutAccounts)

}
