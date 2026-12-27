package moneystack.http.error

import scala.reflect.Enum

import zio.metrics.Metric
import zio.UIO

import moneystack.model.error.AuthError

/**
  * Counts the requests that were not answered, by the reason. A client is only told a part of it.
  *
  * The labels are the names of the cases of our enums, and never something that a client sent: that
  * could be a secret, and each new value would take memory for good.
  */
object RefusalCounter {

  private val refusals =
    Metric.counter("requests_refused_total", "Requests that were not answered, by the reason")

  def count(error: Enum): UIO[Unit] = {
    val (name, problem) = labels(error)
    refusals.tagged("error", name).tagged("problem", problem).increment
  }

  /**
    * The error, and what exactly is wrong if there is more to say. An `Enum`, because the features
    * have errors of their own, and the name of a case is never something that a client sent.
    */
  private[error] def labels(error: Enum): (String, String) = error match {
    case refused: AuthError =>
      val problem = refused match {
        // Only the name of the case. InvalidClaims has a text as well
        case AuthError.InvalidToken(tokenError) => tokenError.productPrefix
        case AuthError.InvalidProof(proofError) => proofError.productPrefix
        case AuthError.Unavailable(dependency)  => dependency
        case AuthError.NoCredentials | AuthError.InvalidRequest | AuthError.NonceNeeded(_) |
            AuthError.InsufficientScope(_) =>
          ""
      }
      (refused.productPrefix, problem)
    case other => (other.productPrefix, "")
  }

}
