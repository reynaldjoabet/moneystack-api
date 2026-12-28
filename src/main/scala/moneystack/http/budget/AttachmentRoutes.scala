package moneystack.http.budget

import java.net.URLEncoder
import java.nio.charset.StandardCharsets.UTF_8
import java.util.UUID

import zio.*
import zio.http.*
import zio.json.{DeriveJsonEncoder, JsonEncoder}

import moneystack.config.ApplicationConfig.UsageConfig
import moneystack.http.{JsonBody, QueryReader, RouteSupport}
import moneystack.http.middleware.UsageLimitMiddleware
import moneystack.model.budget.*
import moneystack.model.EnumCodec
import moneystack.repository.usage.UsageRepository
import moneystack.service.budget.AttachmentService
import resourceserver.http.error.ApiError
import resourceserver.http.middleware.RequestLimitMiddleware
import resourceserver.http.LargeBodies
import resourceserver.model.token.AccessTokenClaims
import resourceserver.model.ConcurrentRequestLimit
import io.github.iltotore.iron.zioJson.given

/**
  * The files of transactions, such as receipts.
  *
  * @param userLimit
  *   for files only, on top of the usual one: a client that sends slowly keeps its place, so a few
  *   users could else take all of them
  * @param fileLimit
  *   for all users together, because each file is in memory as a whole
  */
final class AttachmentRoutes(
    attachmentService: AttachmentService,
    userLimit: UsageLimitMiddleware,
    fileLimit: RequestLimitMiddleware
) {

  import AttachmentRoutes.{*, given}

  private val support = RouteSupport[AttachmentError](failed)
  import support.*

  private val list = Routes(
    Method.GET / "budget" / "attachments" -> handler((req: Request) =>
      withUser(user =>
        QueryReader
          .repeated(req, "transaction")(QueryReader.uuid("transaction id", TransactionId.assume))
          .filterOrFail(_.sizeIs <= MaxTransactions)(
            QueryReader.badRequest(s"Ask for at most $MaxTransactions transactions at once")
          )
          .flatMap(attachmentService.list(user, _))
          .map(JsonBody.ok(_))
      )
    ),
    Method.DELETE / "budget" / "attachments" / uuid("id") -> handler((id: UUID, _: Request) =>
      noContent(user => attachmentService.delete(user, AttachmentId.assume(id)))
    )
  )

  private val files = Routes(
    // The body is the file itself
    Method.POST / "budget" / "transactions" / uuid("id") / "attachments" -> handler(
      (id: UUID, req: Request) =>
        withUser(user =>
          QueryReader
            .withDefault(req, "name", FileName("attachment"))(text => Right(FileName.cleaned(text)))
            .flatMap(fileName =>
              responseOf(
                attachmentService
                  .add(user, TransactionId.assume(id), fileName)(content(req)),
                Status.Created
              )
            )
        )
    ),
    Method.GET / "budget" / "attachments" / uuid("id") -> handler((id: UUID, _: Request) =>
      withUser(user =>
        attachmentService
          .load(user, AttachmentId.assume(id))
          .mapBoth(errorResponse, fileResponse)
      )
    )
  )

  // One that breaks off or is too slow is refused as one that is too large: nothing more of it can be read
  private def content(request: Request): IO[AttachmentError, Chunk[Byte]] =
    request.body.asChunk
      .orElseFail(AttachmentError.TooLarge)
      .disconnect
      .timeoutFail(AttachmentError.TooLarge)(LongestUpload)

  /**
    * Browsers save it and never show it as a page of ours. The server's own headers for every
    * answer forbid scripts, and guessing what it is.
    */
  private def fileResponse(attachment: Attachment, content: Chunk[Byte]): Response = {
    // As RFC 8187 wants it. URLEncoder writes a space as a plus, and leaves the star
    val name =
      URLEncoder.encode(attachment.fileName, UTF_8).replace("+", "%20").replace("*", "%2A")
    Response(
      body = Body.fromChunk(content),
      headers = Headers(
        "Content-Type"        -> attachment.mediaType.key,
        "Content-Disposition" -> s"attachment; filename*=UTF-8''$name"
      )
    )
  }

  val routes: Routes[AccessTokenClaims, Response] =
    list ++ userLimit.limitRequests(files @@ fileLimit.limitConcurrency)

}

object AttachmentRoutes {

  private val MaxTransactions = 500
  private val LongestUpload   = 1.minute

  // 8 files of 10 MB are a tenth of the memory of a Pod
  private val MaxFiles        = ConcurrentRequestLimit(8)
  private val MaxFilesPerUser = ConcurrentRequestLimit(2)

  /**
    * Only the upload of a file.
    */
  val largeBodies: LargeBodies = LargeBodies(
    AttachmentService.MaxBytes,
    request =>
      request.method.name == "POST" && (request.path.segments.toList match {
        case List("budget", "transactions", _, "attachments") => true
        case _                                                => false
      })
  )

  private given JsonEncoder[AttachmentMediaType] =
    EnumCodec(AttachmentMediaType.render, AttachmentMediaType.parse).encoder

  private given JsonEncoder[Attachment] = DeriveJsonEncoder.gen[Attachment]

  /**
    * No `case _`: a new error does not compile until it has an answer.
    */
  private def failed(attachmentError: AttachmentError): ApiError = {
    import AttachmentError.*
    attachmentError match {
      case AttachmentNotFound(_) | TransactionNotFound(_) =>
        ApiError.Missing(attachmentError.toString)
      case WrongMediaType     => ApiError.Invalid("Only JPEG, PNG, WebP and PDF files")
      case TooLarge           => ApiError.BodyTooLarge
      case TooManyAttachments =>
        ApiError.Conflict("At most 10 files for a transaction, and 1 GB for a user")
      case NotSetUp           => ApiError.Conflict("Files are not set up")
      case StorageUnavailable => ApiError.Busy
    }
  }

  val layer: URLayer[AttachmentService & UsageRepository & UsageConfig, AttachmentRoutes] =
    ZLayer.fromZIO(
      for {
        attachmentService <- ZIO.service[AttachmentService]
        usageRepository   <- ZIO.service[UsageRepository]
        usageConfig       <- ZIO.service[UsageConfig]
        userLimit         <- UsageLimitMiddleware.make(
                       usageRepository,
                       usageConfig.copy(maxRequests = MaxFilesPerUser)
                     )
        fileLimit <- RequestLimitMiddleware.make(MaxFiles)
      } yield AttachmentRoutes(attachmentService, userLimit, fileLimit)
    )

}
