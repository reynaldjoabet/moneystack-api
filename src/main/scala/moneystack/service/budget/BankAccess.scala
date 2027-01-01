package moneystack.service.budget

import zio.*
import zio.http.Client

import moneystack.client.akahu.AkahuClient
import moneystack.client.banks.BankClient
import moneystack.client.lunchflow.LunchFlowClient
import moneystack.client.monobank.MonobankClient
import moneystack.client.simplefin.SimpleFinClient
import moneystack.config.BankTokenKeys
import moneystack.infra.PublicHttpClient
import moneystack.model.budget.*

/**
  * What is needed to talk to the providers.
  *
  * @param pause
  *   between two looks for connections whose turn it is
  * @param connectTime
  *   for all calls together that connect a bank. Less than the time limit of these routes in
  *   [[moneystack.http.routes.FeatureRoutes]], so that the user gets the connection as an answer
  */
final case class BankAccess(
    cipher: BankTokenCipher,
    clients: BankProvider => BankClient,
    pause: Duration = 15.seconds,
    connectTime: Duration = 2.minutes
)

object BankAccess {

  /**
    * Builds the cipher and provider clients backed by [[PublicHttpClient]], because users choose
    * the address of their SimpleFIN server.
    */
  def scoped(bankTokenKeys: BankTokenKeys): RIO[Scope, BankAccess] =
    PublicHttpClient
      .verifying()
      .build
      .map(_.get[Client])
      .map(client =>
        BankAccess(
          BankTokenCipher(bankTokenKeys),
          {
            case BankProvider.SimpleFin => SimpleFinClient.withLimits(client)
            case BankProvider.LunchFlow => LunchFlowClient.withLimits(client)
            case BankProvider.Monobank  => MonobankClient.withLimits(client)
            case BankProvider.Akahu     => AkahuClient.withLimits(client)
          }
        )
      )

}
