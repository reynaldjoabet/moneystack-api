package moneystack.http.error

import zio.http.{Response, Status}

import moneystack.model.dpop.DpopChallenge
import moneystack.model.error.{AuthError, ErrorCode, ErrorDescription, ErrorResponse}

/**
  * What a client is told when its token or proof is refused.
  */
object AuthErrorResponse {

  /**
    * As in RFC 6750 section 3.1 and RFC 9449 section 7.1.
    */
  def status(error: AuthError): Status = error match {
    case AuthError.NoCredentials        => Status.Unauthorized
    case AuthError.InvalidRequest       => Status.BadRequest
    case AuthError.InvalidToken(_)      => Status.Unauthorized
    case AuthError.InvalidProof(_)      => Status.Unauthorized
    case AuthError.NonceNeeded(_)       => Status.Unauthorized
    case AuthError.InsufficientScope(_) => Status.Forbidden
    case AuthError.Unavailable(_)       => Status.ServiceUnavailable
  }

  /**
    * The text is fixed and does not say which check failed.
    */
  def response(error: AuthError): Response = ErrorAnswer(status(error), document(error))

  /**
    * The `WWW-Authenticate` header of a refusal. None when new credentials would not help.
    */
  def challenge(error: AuthError): Option[DpopChallenge] = error match {
    // Without credentials there should be no error code (RFC 6750 section 3.1)
    case AuthError.NoCredentials               => Some(DpopChallenge())
    case AuthError.InvalidRequest              => Some(DpopChallenge(error = Some(ErrorCode.InvalidRequest)))
    case AuthError.InvalidToken(_)             => Some(DpopChallenge(error = Some(ErrorCode.InvalidToken)))
    case AuthError.InvalidProof(_)             => Some(DpopChallenge(error = Some(ErrorCode.InvalidDpopProof)))
    case AuthError.NonceNeeded(_)              => Some(DpopChallenge(error = Some(ErrorCode.UseDpopNonce)))
    case AuthError.InsufficientScope(required) =>
      Some(DpopChallenge(scope = Some(required), error = Some(ErrorCode.InsufficientScope)))
    case AuthError.Unavailable(_) => None
  }

  private def document(error: AuthError): ErrorResponse = error match {
    case AuthError.NoCredentials =>
      ErrorResponse(ErrorCode("unauthorized"), Some(ErrorDescription("An access token is needed")))
    case AuthError.InvalidRequest =>
      ErrorResponse(
        ErrorCode.InvalidRequest,
        Some(ErrorDescription("The Authorization header is malformed or there twice"))
      )
    case AuthError.InvalidToken(_) =>
      ErrorResponse(
        ErrorCode.InvalidToken,
        Some(ErrorDescription("The access token cannot be used here"))
      )
    case AuthError.InvalidProof(_) =>
      ErrorResponse(
        ErrorCode.InvalidDpopProof,
        Some(ErrorDescription("The DPoP proof does not fit this request"))
      )
    case AuthError.NonceNeeded(_) =>
      ErrorResponse(
        ErrorCode.UseDpopNonce,
        Some(ErrorDescription("The DPoP proof needs the nonce of this answer"))
      )
    case AuthError.InsufficientScope(_) =>
      ErrorResponse(
        ErrorCode.InsufficientScope,
        Some(ErrorDescription("The access token does not allow this"))
      )
    case AuthError.Unavailable(_) => ErrorAnswer.Unavailable
  }

}
