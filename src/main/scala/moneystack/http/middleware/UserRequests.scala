package moneystack.http.middleware

import zio.*
import zio.http.{Handler, Request, Response, Routes}

import resourceserver.model.jose.Subject
import resourceserver.model.token.AccessTokenClaims

/**
  * For what has to happen around every request of a user.
  */
private[middleware] object UserRequests {

  type Work = ZIO[Scope & AccessTokenClaims, Response, Response]

  /**
    * @param change
    *   gets the user, the request, and what the route does with a request
    */
  def intercept(routes: Routes[AccessTokenClaims, Response])(
      change: (Subject, Request, Request => Work) => Work
  ): Routes[AccessTokenClaims, Response] =
    routes.transform(handler =>
      Handler.scoped[AccessTokenClaims](
        Handler.fromFunctionZIO[Request](request =>
          ZIO.serviceWithZIO[AccessTokenClaims](claims => change(claims.sub, request, handler(_)))
        )
      )
    )

}
