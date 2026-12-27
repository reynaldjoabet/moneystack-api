package moneystack.http.error

import zio.test.*

import moneystack.model.{Scope, ScopeToken}
import moneystack.model.error.{AccessTokenError, AuthError, DpopProofError}

object RefusalCounterSpec extends ZIOSpecDefault {

  // As the features have them
  private enum OtherError {
    case Busy
  }

  private def labels(error: AuthError) = RefusalCounter.labels(error)

  def spec = suite("RefusalCounter")(
    test("names the error and the problem") {
      assertTrue(
        labels(AuthError.InvalidToken(AccessTokenError.Expired)) == ("InvalidToken", "Expired"),
        labels(AuthError.InvalidProof(DpopProofError.AlreadyUsed)) ==
          ("InvalidProof", "AlreadyUsed"),
        labels(AuthError.Unavailable("used proofs")) == ("Unavailable", "used proofs"),
        labels(AuthError.NoCredentials) == ("NoCredentials", ""),
        RefusalCounter.labels(OtherError.Busy) == ("Busy", "")
      )
    },
    test("leaves out texts that could have a part of what a client sent") {
      assertTrue(
        labels(AuthError.InvalidToken(AccessTokenError.InvalidClaims("sent \"text\""))) ==
          ("InvalidToken", "InvalidClaims"),
        labels(AuthError.InvalidProof(DpopProofError.InvalidClaims("sent \"text\""))) ==
          ("InvalidProof", "InvalidClaims"),
        labels(AuthError.InsufficientScope(Scope(ScopeToken("accounts:read")))) ==
          ("InsufficientScope", "")
      )
    }
  )

}
