package moneystack.service.budget

import zio.*

import moneystack.client.banks.BankClient.Failure
import moneystack.model.budget.BankProvider
import resourceserver.infra.{HttpClient, LogContext}

private[budget] object BankFailureLog {

  def warn(message: String, provider: BankProvider, failure: Failure): UIO[Unit] = {
    val (reason, cause) = failure match {
      case Failure.TokensRefused      => ("tokens refused", None)
      case Failure.TooManyRequests(_) => ("too many requests", None)
      case Failure.Unreachable(cause) => (s"unreachable: ${kindOf(cause)}", None)
      case Failure.Refused(status)    => (s"status $status", None)
      case Failure.Malformed(problem) => ("unexpected answer", Some(problem))
    }
    ZIO.logWarning(message) @@ LogContext.details(
      (List("provider" -> provider.key, "reason" -> reason) ++ cause.map("problem" -> _))*
    )
  }

  // Not the exception itself, whose message can have the address that a user gave us
  private def kindOf(cause: HttpClient.Failure): String = {
    import HttpClient.Failure.*
    cause match {
      case TransportError(exception) => exception.getClass.getSimpleName
      case TimedOut                  => "timed out"
      case TooLarge                  => "answer too large"
    }
  }

}
