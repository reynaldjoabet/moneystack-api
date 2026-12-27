package moneystack.http

import zio.*
import zio.http.{handler, Method, Request, Response, Routes}
import zio.test.*

import moneystack.http.middleware.AuthMiddleware
import moneystack.model.{HttpsUrl, PublicUrl, Scope as OAuthScope, ScopeToken, VerifiedRequest}
import moneystack.model.dpop.ReceivedRequest
import moneystack.model.error.AuthError
import moneystack.service.RequestVerifier

object ApiRoutesSpec extends ZIOSpecDefault {

  private val refuseAll = new RequestVerifier {
    def verify(
        authorizationHeaders: List[String],
        proofHeaders: List[String],
        request: ReceivedRequest,
        requiredScope: Option[OAuthScope]
    ): IO[AuthError, VerifiedRequest] = ZIO.fail(AuthError.NoCredentials)
  }

  private val authMiddleware = AuthMiddleware(
    refuseAll,
    PublicUrl("https://api.example.com"),
    HttpsUrl("https://api.example.com/.well-known/oauth-protected-resource")
  )

  def spec = suite("ApiRoutes")(
    test("routes that nobody decided about cannot be served") {
      for {
        forgotten <-
          typeCheck(
            """moneystack.http.health.ReadinessDrain.serve(zio.Duration.Zero)(_ => zio.http.Routes.empty)"""
          )
        added <- typeCheck(
                   """moneystack.http.ApiRoutes.empty ++ zio.http.Routes.empty"""
                 )
        decided <-
          typeCheck(
            """moneystack.http.health.ReadinessDrain.serve(zio.Duration.Zero)(_ => moneystack.http.ApiRoutes.public(zio.http.Routes.empty))"""
          )
      } yield assertTrue(
        forgotten.left.exists(_.contains("ApiRoutes")),
        added.left.exists(_.contains("ApiRoutes")),
        decided.isRight
      )
    },
    test("a protected route is not run without a token, also when it does not read the claims") {
      for {
        wasRun <- Ref.make(false)
        routes  = authMiddleware
                   .protect(OAuthScope(ScopeToken("accounts:read")))(
                     Routes(Method.GET / "accounts" -> handler(wasRun.set(true).as(Response.ok)))
                   )
                   .routes
        answer <- ZIO.scoped(routes.runZIO(Request.get("/accounts")))
        ran    <- wasRun.get
      } yield assertTrue(answer.status.code == 401, !ran)
    }
  ) @@ TestAspect.silentLogging

}
