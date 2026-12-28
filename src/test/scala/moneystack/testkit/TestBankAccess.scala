package moneystack.testkit

import java.time.Instant

import zio.*

import moneystack.banks.{BankClient, BankTokenCipher, BankTokens}
import moneystack.model.budget.*
import moneystack.model.money.CurrencyCode
import moneystack.model.text.Title
import moneystack.service.budget.BankConnectionService.BankAccess

/**
  * Providers that answer what a test says, and remember what they were asked.
  */
final class TestBankAccess private (
    answer: Ref[TestBankAccess.Answer],
    askedFor: Ref[List[List[BankClient.WantedAccount]]]
) {

  import TestBankAccess.*

  def answerWith(next: Answer): UIO[Unit] = answer.set(next)

  /**
    * The accounts of each request, the last one last.
    */
  val asked: UIO[List[List[BankClient.WantedAccount]]] = askedFor.get.map(_.reverse)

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
              BankClient.Connected(
                BankTokens.either(s"kept-${bankTokens.token}", None).getOrElse(bankTokens),
                None
              )
            )

        def accounts(bankTokens: BankTokens) = ZIO.succeed(providerAccounts)

        def transactions(
            bankTokens: BankTokens,
            wanted: List[BankClient.WantedAccount],
            now: Instant
        ) = askedFor.update(wanted :: _) *> answer.get.flatMap(_(bankTokens, wanted, now))
      },
    // The tests say when
    pause = 1.day
  )

}

object TestBankAccess {

  type Answer = (
      BankTokens,
      List[BankClient.WantedAccount],
      Instant
  ) => IO[BankClient.Failure, BankClient.Statements]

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
    BankTokenCipher
      .either(java.util.Base64.getEncoder.encodeToString(Array.tabulate(32)(n => (n * 7).toByte)))
      .fold(problem => throw IllegalStateException(problem), identity)

  /**
    * The same transactions for every account, and everything until now.
    */
  def all(transactions: ProviderTransaction*): Answer = (_, wanted, now) =>
    ZIO.succeed(
      BankClient.Statements(
        wanted.map(account => BankClient.AccountStatement(account.id, transactions.toList, now))
      )
    )

  val make: UIO[TestBankAccess] =
    (Ref.make(all()) <*> Ref.make(List.empty[List[BankClient.WantedAccount]]))
      .map(new TestBankAccess(_, _))

}
