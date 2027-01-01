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
import moneystack.service.budget.{BankAccess, BankTokenCipher}

/**
  * Providers that answer what a test says, and remember what they were asked.
  */
final class TestBankAccess private (
    answer: Ref[TestBankAccess.Answer],
    askedFor: Ref[List[List[WantedAccount]]]
) {

  import TestBankAccess.*

  def answerWith(next: Answer): UIO[Unit] = answer.set(next)

  /**
    * The accounts of each request, the last one last.
    */
  val asked: UIO[List[List[WantedAccount]]] = askedFor.get.map(_.reverse)

  val bankAccess: BankAccess = BankAccess(
    cipher,
    _ =>
      new BankClient {
        val pause: Duration = 1.minute

        // As SimpleFIN: what is kept is not what the user has
        def connect(bankTokens: BankTokens) =
          if (bankTokens.token == "wrong") ZIO.fail(BankClient.Failure.TokensRefused)
          else
            ZIO.succeed(
              ConnectedProvider(
                BankTokens.either(s"kept-${bankTokens.token}", None).getOrElse(bankTokens),
                None
              )
            )

        def accounts(bankTokens: BankTokens) = ZIO.succeed(providerAccounts)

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
    * The same providers, but each call first waits.
    */
  def slow(connectDelay: Duration, accountsDelay: Duration): BankAccess =
    bankAccess.copy(clients = provider => {
      val bankClient = bankAccess.clients(provider)
      new BankClient {
        val pause: Duration = bankClient.pause

        def connect(bankTokens: BankTokens) = bankClient.connect(bankTokens).delay(connectDelay)

        def accounts(bankTokens: BankTokens) = bankClient.accounts(bankTokens).delay(accountsDelay)

        def transactions(
            bankTokens: BankTokens,
            wanted: List[WantedAccount],
            now: Instant
        ) = bankClient.transactions(bankTokens, wanted, now)
      }
    })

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
    (Ref.make(all()) <*> Ref.make(List.empty[List[WantedAccount]]))
      .map(new TestBankAccess(_, _))

}
