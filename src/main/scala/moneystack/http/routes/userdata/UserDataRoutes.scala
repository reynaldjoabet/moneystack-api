package moneystack.http.routes.userdata

import zio.http.*

import moneystack.http.request.QueryReader
import moneystack.http.response.userdata.SharedAccountsRefusal
import moneystack.http.response.ResponseEncoder
import moneystack.http.routes.RouteSupport
import moneystack.http.JsonBody
import moneystack.model.budget.SharedBudgetAccount
import moneystack.model.error.UserDeletionError
import moneystack.model.UserDeletion
import moneystack.service.userdata.UserDeletionService
import io.github.iltotore.iron.jsoniter.given
import resourceserver.model.token.AccessTokenClaims

/**
  * What a user can do with all of their data at once, under `/me`.
  */
final class UserDataRoutes(userDeletionService: UserDeletionService) {

  import UserDataRoutes.{*, given}

  private val support = RouteSupport[Nothing](identity)
  import support.*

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
        } yield JsonBody.respond(Status.Accepted, userDeletion)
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

  private given ResponseEncoder[UserDeletion]        = ResponseEncoder.derived[UserDeletion]
  private given ResponseEncoder[SharedBudgetAccount] = ResponseEncoder.derived[SharedBudgetAccount]

  private given ResponseEncoder[SharedAccountsRefusal] =
    ResponseEncoder.derived[SharedAccountsRefusal]

  /**
    * Here and not in `http/error`, because an `ApiError` has no place for the accounts.
    */
  private def refusalOf(userDeletionError: UserDeletionError): Response = userDeletionError match {
    case UserDeletionError.AccountsAreShared(sharedBudgetAccounts) =>
      JsonBody.respond(
        Status.Conflict,
        SharedAccountsRefusal(
          "shared_accounts",
          "Others would lose these accounts too. Send endSharing=true to delete them anyway",
          sharedBudgetAccounts
        )
      )
  }

}
