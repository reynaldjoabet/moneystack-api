package moneystack.http.routes.budget

import java.util.UUID

import zio.*
import zio.http.*
import zio.json.JsonEncoder

import moneystack.client.banks.BankTokens
import moneystack.http.error.BankConnectionApiError
import moneystack.http.request.budget.{given, *}
import moneystack.http.response.budget.given
import moneystack.http.routes.RouteSupport
import moneystack.model.budget.*
import moneystack.model.error.BankConnectionError
import moneystack.service.budget.BankConnectionService
import resourceserver.http.middleware.ConcurrencyLimitMiddleware
import resourceserver.model.token.AccessTokenClaims
import resourceserver.model.ConcurrentRequestLimit

/**
  * The connections to a user's banks.
  *
  * @param providerLimit
  *   for all users together, for what waits for a provider
  */
final class BankConnectionRoutes(
    bankConnectionService: BankConnectionService,
    providerLimit: ConcurrencyLimitMiddleware
) {

  private val support = RouteSupport[BankConnectionError](BankConnectionApiError.of)
  import support.*

  val readRoutes: Routes[AccessTokenClaims, Response] = Routes(
    Method.GET / "budget" / "bank-connections" -> handler((_: Request) =>
      respond(bankConnectionService.list)
    )
  )

  private val withoutProvider = Routes(
    Method.DELETE / "budget" / "bank-connections" / uuid("id") -> handler((id: UUID, _: Request) =>
      noContent(user => bankConnectionService.delete(user, BankConnectionId.assume(id)))
    ),
    Method.PUT / "budget" / "bank-connections" / uuid("id") / "accounts" / uuid("accountId") ->
      handler((id: UUID, accountId: UUID, req: Request) =>
        withBody[BankAccountLink, BankConnectionView](req)((user, bankAccountLink) =>
          bankConnectionService.link(
            user,
            BankConnectionId.assume(id),
            ConnectedBankAccountId.assume(accountId),
            bankAccountLink
          )
        )
      ),
    Method.POST / "budget" / "bank-connections" / uuid("id") / "sync" -> handler(
      (id: UUID, _: Request) =>
        noContent(user => bankConnectionService.requestSync(user, BankConnectionId.assume(id)))
    )
  )

  private val withProvider = Routes(
    Method.POST / "budget" / "bank-connections" -> handler((req: Request) =>
      withBody[NewBankConnection, BankConnectionView](req, Status.Created)(
        (user, newBankConnection) =>
          bankConnectionService.connect(
            user,
            newBankConnection.provider,
            newBankConnection.name,
            newBankConnection.bankTokens
          )
      )
    ),
    Method.PUT / "budget" / "bank-connections" / uuid("id") / "tokens" -> handler(
      (id: UUID, req: Request) =>
        withBody[BankTokens, BankConnectionView](req)((user, bankTokens) =>
          bankConnectionService.replaceTokens(user, BankConnectionId.assume(id), bankTokens)
        )
    ),
    Method.POST / "budget" / "bank-connections" / uuid("id") / "refresh" -> handler(
      (id: UUID, _: Request) =>
        respond(user => bankConnectionService.refresh(user, BankConnectionId.assume(id)))
    )
  )

  val writeRoutes: Routes[AccessTokenClaims, Response] =
    withoutProvider

  val providerRoutes: Routes[AccessTokenClaims, Response] =
    withProvider @@ providerLimit.limitConcurrency

}

object BankConnectionRoutes {

  private val MaxProviderRequests = ConcurrentRequestLimit(16)

  val layer: URLayer[BankConnectionService, BankConnectionRoutes] =
    ZLayer.fromZIO(
      ZIO.serviceWithZIO[BankConnectionService](bankConnectionService =>
        ConcurrencyLimitMiddleware
          .make(MaxProviderRequests)
          .map(BankConnectionRoutes(bankConnectionService, _))
      )
    )

}
