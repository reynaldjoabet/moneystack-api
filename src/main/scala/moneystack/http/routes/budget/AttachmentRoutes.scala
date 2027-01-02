package moneystack.http.routes.budget

import java.net.URLEncoder
import java.nio.charset.StandardCharsets.UTF_8
import java.util.UUID

import zio.*
import zio.http.*
import zio.stream.ZStream

import moneystack.attachments.StagedUpload
import moneystack.config.UsageConfig
import moneystack.http.error.AttachmentApiError
import moneystack.http.middleware.UsageLimitMiddleware
import moneystack.http.request.QueryReader
import moneystack.http.response.budget.given
import moneystack.http.response.JsonResponse
import moneystack.http.routes.UserRequestHandler
import moneystack.model.budget.*
import moneystack.model.error.AttachmentError
import moneystack.repository.UsageRepository
import moneystack.service.budget.AttachmentService
import resourceserver.http.middleware.ConcurrencyLimitMiddleware
import resourceserver.http.LargeBodyPolicy
import resourceserver.model.token.AccessTokenClaims
import resourceserver.model.ConcurrentRequestLimit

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
    fileLimit: ConcurrencyLimitMiddleware
) {

  import AttachmentRoutes.*

  private val userRequestHandler = UserRequestHandler[AttachmentError](AttachmentApiError.of)
  import userRequestHandler.*

  private val list = Routes(
    Method.GET / "budget" / "attachments" -> handler((req: Request) =>
      withUser(user =>
        QueryReader
          .repeated(req, "transaction")(QueryReader.uuid("transaction id", TransactionId.assume))
          .filterOrFail(_.sizeIs <= MaxTransactions)(
            QueryReader.badRequest(s"Ask for at most $MaxTransactions transactions at once")
          )
          .flatMap(attachmentService.list(user, _))
          .map(JsonResponse.ok(_))
      )
    ),
    Method.DELETE / "budget" / "attachments" / uuid("id") -> handler((id: UUID, _: Request) =>
      noContent(user => attachmentService.delete(user, AttachmentId.assume(id)))
    )
  )

  private val upload = Routes(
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
    )
  )

  private val download = Routes(
    Method.GET / "budget" / "attachments" / uuid("id") -> handler((id: UUID, _: Request) =>
      withUser(user =>
        attachmentService
          .load(user, AttachmentId.assume(id))
          .mapBoth(errorResponse, fileResponse)
      )
    )
  )

  // Streams to a temp file without buffering up to 10 MB in heap. One that breaks off or is too
  // slow is refused as too large: nothing more of it can be read
  private def content(request: Request): ZIO[Scope, AttachmentError, StagedUpload] =
    StagedUpload
      .fromStream(request.body.asStream, AttachmentService.MaxBytes)
      .mapError {
        case StagedUpload.Error.TooLarge | StagedUpload.Error.Unreadable(_) =>
          AttachmentError.TooLarge
        case StagedUpload.Error.DiskFailed(_) => AttachmentError.StorageUnavailable
      }
      .disconnect
      .timeoutFail(AttachmentError.TooLarge)(LongestUpload)

  /**
    * Browsers save it and never show it as a page of ours. The server's own headers for every
    * answer forbid scripts, and guessing what it is.
    */
  private def fileResponse(
      attachment: Attachment,
      content: ZStream[Any, Throwable, Byte]
  ): Response = {
    // As RFC 8187 wants it. URLEncoder writes a space as a plus, and leaves the star
    val name =
      URLEncoder.encode(attachment.fileName, UTF_8).replace("+", "%20").replace("*", "%2A")
    Response(
      body = Body.fromStream(content, attachment.sizeBytes.toLong),
      headers = Headers(
        "Content-Type"        -> attachment.mediaType.key,
        "Content-Disposition" -> s"attachment; filename*=UTF-8''$name"
      )
    )
  }

  val routes: Routes[AccessTokenClaims, Response] = list

  val uploads: Routes[AccessTokenClaims, Response] =
    userLimit.limitRequests(upload @@ fileLimit.limitConcurrency)

  val downloads: Routes[AccessTokenClaims, Response] =
    userLimit.limitRequests(download @@ fileLimit.limitConcurrency)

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
  val largeBodies: LargeBodyPolicy = LargeBodyPolicy(
    AttachmentService.MaxBytes,
    request =>
      request.method.name == "POST" && (request.path.segments.toList match {
        case List("budget", "transactions", _, "attachments") => true
        case _                                                => false
      })
  )

  val layer: URLayer[AttachmentService & UsageRepository & UsageConfig, AttachmentRoutes] =
    ZLayer.fromZIO(
      ZIO.fromFunctionZIO(
        (
            attachmentService: AttachmentService,
            usageRepository: UsageRepository,
            usageConfig: UsageConfig
        ) =>
          for {
            userLimit <- UsageLimitMiddleware.make(
                           usageRepository,
                           usageConfig.copy(maxRequests = MaxFilesPerUser)
                         )
            fileLimit <- ConcurrencyLimitMiddleware.make(MaxFiles)
          } yield AttachmentRoutes(attachmentService, userLimit, fileLimit)
      )
    )

}
