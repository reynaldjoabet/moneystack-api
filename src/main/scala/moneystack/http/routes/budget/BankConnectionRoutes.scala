package moneystack.http.routes.budget

import java.util.UUID

import zio.*
import zio.http.*

import moneystack.client.banks.BankTokens
import moneystack.http.error.BankConnectionApiError
import moneystack.http.request.budget.{given, *}
import moneystack.http.response.budget.given
import moneystack.http.routes.HandlerSupport
import moneystack.model.budget.*
import moneystack.model.error.BankConnectionError
import moneystack.service.budget.BankConnectionService
import resourceserver.model.token.AccessTokenClaims

/**
  * The connections to a user's banks. What needs a provider is answered with 202: a worker does it
  * a moment later, and `status` in the list says when it is done.
  */
final class BankConnectionRoutes(bankConnectionService: BankConnectionService) {

  private val handlerSupport =
    HandlerSupport[BankConnectionError](BankConnectionApiError.of)

  import handlerSupport.*

  val readRoutes: Routes[AccessTokenClaims, Response] = Routes(
    Method.GET / "budget" / "bank-connections" -> handler((_: Request) =>
      respond(bankConnectionService.list)
    )
  )

  val writeRoutes: Routes[AccessTokenClaims, Response] = Routes(
    Method.DELETE / "budget" / "bank-connections" / uuid("id") -> handler((id: UUID, _: Request) =>
      noContent(user => bankConnectionService.delete(user, BankConnectionId.assume(id)))
    ),
    Method.PUT / "budget" / "bank-connections" / uuid("id") / "accounts" / uuid("accountId") ->
      handler((id: UUID, accountId: UUID, req: Request) =>
        withJsonBody[LinkBankAccountRequest, BankConnectionView](req)(
          (user, linkBankAccountRequest) =>
            bankConnectionService.link(
              user,
              BankConnectionId.assume(id),
              ConnectedBankAccountId.assume(accountId),
              linkBankAccountRequest.toBankAccountLink
            )
        )
      ),
    Method.POST / "budget" / "bank-connections" / uuid("id") / "sync" -> handler(
      (id: UUID, _: Request) =>
        noContent(user => bankConnectionService.requestSync(user, BankConnectionId.assume(id)))
    ),
    Method.POST / "budget" / "bank-connections" -> handler((req: Request) =>
      withJsonBody[NewBankConnection, BankConnectionView](req, Status.Accepted)(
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
        withJsonBody[BankTokens, BankConnectionView](req, Status.Accepted)((user, bankTokens) =>
          bankConnectionService.replaceTokens(user, BankConnectionId.assume(id), bankTokens)
        )
    ),
    Method.POST / "budget" / "bank-connections" / uuid("id") / "refresh" -> handler(
      (id: UUID, _: Request) =>
        withUser(user =>
          toResponse(
            bankConnectionService.refresh(user, BankConnectionId.assume(id)),
            Status.Accepted
          )
        )
    )
  )

}

object BankConnectionRoutes {

  val layer: URLayer[BankConnectionService, BankConnectionRoutes] =
    ZLayer.derive[BankConnectionRoutes]

}
