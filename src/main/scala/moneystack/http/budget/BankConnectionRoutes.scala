package moneystack.http.budget

import java.util.UUID

import zio.*
import zio.http.*
import zio.json.{DeriveJsonDecoder, DeriveJsonEncoder, JsonCodec, JsonDecoder, JsonEncoder}

import moneystack.banks.BankTokens
import moneystack.http.RouteSupport
import moneystack.model.budget.*
import moneystack.model.text.Title
import moneystack.model.EnumCodec
import moneystack.service.budget.BankConnectionService
import resourceserver.http.error.ApiError
import resourceserver.http.middleware.RequestLimitMiddleware
import resourceserver.model.token.AccessTokenClaims
import resourceserver.model.ConcurrentRequestLimit
import io.github.iltotore.iron.zioJson.given

/**
  * The connections to a user's banks.
  *
  * @param providerLimit
  *   for all users together, for what waits for a provider
  */
final class BankConnectionRoutes(
    bankConnectionService: BankConnectionService,
    providerLimit: RequestLimitMiddleware
) {

  import BankConnectionRoutes.{*, given}

  private val support = RouteSupport[BankConnectionError](failed)
  import support.*

  private val withoutProvider = Routes(
    Method.GET / "budget" / "bank-connections" -> handler((_: Request) =>
      respond(bankConnectionService.list)
    ),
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

  val routes: Routes[AccessTokenClaims, Response] =
    withoutProvider ++ withProvider @@ providerLimit.limitConcurrency

}

object BankConnectionRoutes {

  private val MaxProviderRequests = ConcurrentRequestLimit(16)

  /**
    * Without the tokens as text, so that they are not printed with the rest.
    */
  private final case class NewBankConnection(
      provider: BankProvider,
      name: Option[Title],
      bankTokens: BankTokens
  )

  private final case class NewBankConnectionBody(
      provider: BankProvider,
      name: Option[Title],
      token: String,
      appToken: Option[String]
  )

  private final case class BankTokensBody(token: String, appToken: Option[String])

  private given JsonCodec[BankProvider] = EnumCodec(BankProvider.render, BankProvider.parse)

  private given JsonEncoder[BankConnectionProblem] =
    EnumCodec(BankConnectionProblem.render, BankConnectionProblem.parse).encoder

  private given JsonDecoder[BankAccountLink]      = DeriveJsonDecoder.gen[BankAccountLink]
  private given JsonEncoder[BankConnection]       = DeriveJsonEncoder.gen[BankConnection]
  private given JsonEncoder[ConnectedBankAccount] = DeriveJsonEncoder.gen[ConnectedBankAccount]
  private given JsonEncoder[BankConnectionView]   = DeriveJsonEncoder.gen[BankConnectionView]

  private given JsonDecoder[BankTokens] =
    DeriveJsonDecoder
      .gen[BankTokensBody]
      .mapOrFail(body => BankTokens.either(body.token, body.appToken))

  private given JsonDecoder[NewBankConnection] =
    DeriveJsonDecoder
      .gen[NewBankConnectionBody]
      .mapOrFail(body =>
        BankTokens
          .either(body.token, body.appToken)
          .filterOrElse(
            tokens => tokens.appToken.isDefined == (body.provider == BankProvider.Akahu),
            "akahu needs an appToken, and the others have none"
          )
          .map(NewBankConnection(body.provider, body.name, _))
      )

  /**
    * No `case _`: a new error does not compile until it has an answer.
    */
  private def failed(bankConnectionError: BankConnectionError): ApiError = {
    import BankConnectionError.*
    bankConnectionError match {
      case BankConnectionNotFound(_) | ConnectedBankAccountNotFound(_) | BudgetAccountNotFound(_) =>
        ApiError.Missing(bankConnectionError.toString)
      case NotSetUp                              => ApiError.Conflict("Bank connections are not set up")
      case TokensRefused(BankProvider.SimpleFin) =>
        ApiError.Invalid(
          "SimpleFIN refused the token. Each one works once. If you have not used this one, " +
            "somebody else may have: disable it at SimpleFIN"
        )
      case TokensRefused(_)       => ApiError.Invalid("The provider refused the token")
      case TooManyRequests        => ApiError.Conflict("The provider wants you to wait a few minutes")
      case ProviderUnavailable    => ApiError.Conflict("The provider did not answer. Try again later")
      case TooManyBankConnections => ApiError.Conflict("At most 10 bank connections")
      case OtherCurrency          => ApiError.Invalid("The two accounts have different currencies")
      case SyncedJustNow          =>
        ApiError.Conflict("It was synchronized in the last hour, or it needs new tokens")
    }
  }

  val layer: URLayer[BankConnectionService, BankConnectionRoutes] =
    ZLayer.fromZIO(
      ZIO.serviceWithZIO[BankConnectionService](bankConnectionService =>
        RequestLimitMiddleware
          .make(MaxProviderRequests)
          .map(BankConnectionRoutes(bankConnectionService, _))
      )
    )

}
