package moneystack.http.routes.userdata

import zio.http.*

import moneystack.http.request.QueryReader
import moneystack.http.response.userdata.{SharedAccountsResponse, given}
import moneystack.http.response.JsonResponse
import moneystack.http.routes.UserRequestHandler
import moneystack.model.error.UserDeletionError
import moneystack.service.userdata.UserDeletionService
import resourceserver.model.token.AccessTokenClaims

/**
  * What a user can do with all of their data at once, under `/me`.
  */
final class UserDataRoutes(userDeletionService: UserDeletionService) {

  import UserDataRoutes.*

  private val userRequestHandler = UserRequestHandler[Nothing](identity)
  import userRequestHandler.*

  /**
    * Can't be undone. When others can see accounts of the user, it is refused with a list of them,
    * until it is sent with `endSharing=true`.
    */
  val deletion: Routes[AccessTokenClaims, Response] = Routes(
    Method.DELETE / "me" / "data" -> handler((request: Request) =>
      withUser(user =>
        for {
          endSharing   <- QueryReader.withDefault(request, "endSharing", false)(QueryReader.boolean)
          userDeletion <-
            userDeletionService.request(user, endSharing).mapError(refusalOf)
        } yield JsonResponse.withStatus(Status.Accepted, userDeletion)
      )
    )
  )

  /**
    * 404 when none is going on: it is done, or nobody asked for it.
    */
  val progress: Routes[AccessTokenClaims, Response] = Routes(
    Method.GET / "me" / "data" / "deletion" -> handler((_: Request) =>
      withUser(user => userDeletionService.find(user).map(orNotFound(_)))
    )
  )

}

object UserDataRoutes {

  /**
    * Here and not in `http/error`, because an `ApiError` has no place for the accounts.
    */
  private def refusalOf(userDeletionError: UserDeletionError): Response = userDeletionError match {
    case UserDeletionError.AccountsAreShared(sharedBudgetAccounts) =>
      JsonResponse.withStatus(
        Status.Conflict,
        SharedAccountsResponse(
          "shared_accounts",
          "Others would lose these accounts too. Send endSharing=true to delete them anyway",
          sharedBudgetAccounts
        )
      )
  }

}
