package moneystack.http

import java.util.UUID

import zio.*
import zio.test.*

import moneystack.attachments.{AttachmentStorage, StagedUpload}
import moneystack.model.budget.{AttachmentId, AttachmentMediaType, FileName}
import moneystack.repository.budget.AttachmentRepository
import moneystack.repository.UserDatabase
import moneystack.service.budget.AttachmentService
import moneystack.testkit.{TestApiServer, TestAttachmentStorage, TestUser}
import resourceserver.infra.PostgresDatabase
import resourceserver.testkit.{TestDatabase, TestResourceServer}
import resourceserver.testkit.TestHttpClient.Reply
import com.augustnagro.magnum.*

/**
  * Files of transactions, from the upload to the folder that they are kept in.
  */
object AttachmentSpec extends ZIOSpecDefault {

  private val Pdf = "%PDF-1.7 receipt"

  private def id(reply: Reply): String =
    """"id":"([^"]+)"""".r
      .findFirstMatchIn(reply.body)
      .flatMap(m => Option(m.group(1)))
      .getOrElse("")

  /**
    * Remembers what is there, and fails when a test says so.
    */
  private final class TestStorage(
      storage: AttachmentStorage,
      ids: Ref[Set[UUID]],
      down: Ref[Boolean]
  ) extends AttachmentStorage {

    private val check = ZIO.fail(RuntimeException("down")).whenZIO(down.get).unit

    def store(attachmentId: AttachmentId, upload: StagedUpload, mediaType: String) =
      check *> storage.store(attachmentId, upload, mediaType) *> ids.update(_ + attachmentId.value)

    def load(attachmentId: AttachmentId) = check *> storage.load(attachmentId)

    def delete(attachmentId: AttachmentId) =
      check *> storage.delete(attachmentId) *> ids.update(_ - attachmentId.value)

    val count: UIO[Int]                     = ids.get.map(_.size)
    def setDown(isDown: Boolean): UIO[Unit] = down.set(isDown)

  }

  private final case class Fixture(
      database: TestDatabase,
      server: TestResourceServer,
      storage: TestStorage,
      attachmentService: AttachmentService
  ) {

    def user(name: String): TestUser = TestUser(server, name, "budget:read budget:write")

    val anna: TestUser = user("anna")

    def execute(statement: String): UIO[Unit] =
      database.transact { val _ = Frag(statement, Nil, FragWriter.empty).update.run() }

    val rows: UIO[Int] = database.transact(
      sql"SELECT count(*)::int4 FROM budget.attachments".query[Int].run().sum
    )

    def account(name: String): Task[String] = anna(
      "POST",
      "/budget/accounts",
      s"""{"name":"$name","kind":"cash","currency":"USD"}"""
    ).map(id)

    def transaction(account: String, kind: String = "expense", more: String = ""): Task[String] =
      anna(
        "POST",
        "/budget/transactions",
        s"""{"budgetAccountId":"$account","kind":"$kind","amountMinor":5,"date":"2026-01-05","title":"T"$more}"""
      ).map(id)

    def upload(transaction: String, body: String = Pdf, name: String = "a.pdf"): Task[Reply] =
      anna("POST", s"/budget/transactions/$transaction/attachments?name=$name", body)

    def share(account: String, member: String): Task[Unit] =
      anna("POST", s"/budget/accounts/$account/shares", s"""{"userId":"$member"}""") *>
        user(member)("POST", s"/budget/invitations/$account/accept").unit

  }

  private val fixture =
    for {
      database <- TestDatabase.scoped()
      folder   <- TestAttachmentStorage.scoped
      storage  <- (Ref.make(Set.empty[UUID]) <*> Ref.make(false)).map(TestStorage(folder, _, _))
      server   <- TestApiServer.start(Some(database), attachmentStorage = Some(storage))
      common   <- PostgresDatabase.scoped(database.config).flatMap(UserDatabase.make)
    } yield Fixture(
      database,
      server,
      storage,
      AttachmentService(AttachmentRepository(common), Some(storage))
    )

  def spec = suite("Attachments")(
    test("a file comes back as it was, as a download and never as a page") {
      for {
        found       <- fixture
        transaction <- found.account("A").flatMap(found.transaction(_))
        added       <- found.upload(transaction, name = "caf%C3%A9%20%22x%22%2F..%2F%0D%0Ay.pdf")
        listed      <- found.anna("GET", s"/budget/attachments?transaction=$transaction")
        loaded      <- found.anna("GET", s"/budget/attachments/${id(added)}")
        deleted     <- found.anna("DELETE", s"/budget/attachments/${id(added)}")
        again       <- found.anna("GET", s"/budget/attachments/${id(added)}")
        left        <- found.rows <*> found.storage.count
      } yield assertTrue(
        added.status == 201,
        listed.body == s"[${added.body}]",
        loaded.body == Pdf,
        loaded.headers.get("content-type").contains("application/pdf"),
        loaded.headers
          .get("content-disposition")
          .contains("attachment; filename*=UTF-8''caf%C3%A9%20%22x%22_.._y.pdf"),
        loaded.headers.get("x-content-type-options").contains("nosniff"),
        loaded.headers.get("content-security-policy").exists(_.startsWith("default-src 'none'")),
        (deleted.status, again.status) == (204, 404),
        left == (0, 0)
      )
    },
    test("only pictures and PDF files, whatever the name says, up to 10 MB") {
      for {
        found       <- fixture
        transaction <- found.account("A").flatMap(found.transaction(_))
        wrong       <-
          ZIO.foreach(
            List("<html><script>1</script>", "<svg xmlns=\"x\"/>", "", "RIFFxxxxWAVE", " %PDF-1")
          )(found.upload(transaction, _))
        largest <- found.upload(transaction, "%PDF-" + "x" * (10 * 1024 * 1024 - 5))
        // The server may close the connection before it has read all of it
        tooLarge <- found.upload(transaction, "%PDF-" + "x" * (10 * 1024 * 1024 - 4)).either
        // Other routes still take 64 KB
        elsewhere <- found.anna("POST", "/budget/tags", " " * 70000).either
        left      <- found.rows
      } yield assertTrue(
        wrong.map(_.status) == List(400, 400, 400, 400, 400),
        largest.status == 201,
        tooLarge.fold(_ => true, _.status == 413),
        elsewhere.fold(_ => true, _.status == 413),
        left == 1
      )
    },
    test("whoever sees the transaction sees its files, but only the owner changes them") {
      for {
        found    <- fixture
        shared   <- found.account("Shared")
        hidden   <- found.account("Hidden")
        plain    <- found.transaction(shared)
        transfer <- found.transaction(shared, "transfer", s""","toBudgetAccountId":"$hidden"""")
        plainId  <- found.upload(plain).map(id)
        moveId   <- found.upload(transfer).map(id)
        ben       = found.user("ben")
        list      =
          ben("GET", s"/budget/attachments?transaction=$plain&transaction=$transfer").map(_.body)
        before <- list
        _      <- found.share(shared, "ben")
        after  <- list
        loaded <- ben("GET", s"/budget/attachments/$plainId")
        moved  <- ben("GET", s"/budget/attachments/$moveId")
        added  <- ben("POST", s"/budget/transactions/$plain/attachments", Pdf)
        gone   <- ben("DELETE", s"/budget/attachments/$plainId")
        _      <- found.anna("DELETE", s"/budget/accounts/$shared/shares/ben")
        ended  <- list
      } yield assertTrue(
        before == "[]",
        after.contains(plainId),
        // Of a transfer to an account that they can't see, the note is left out too
        !after.contains(moveId),
        (loaded.status, moved.status, added.status, gone.status) == (200, 404, 404, 404),
        ended == "[]"
      )
    },
    test("10 files for a transaction, and 1 GB for a user, also when many come at once") {
      for {
        found       <- fixture
        account     <- found.account("A")
        transaction <- found.transaction(account)
        other       <- found.transaction(account)
        // Two at a time, as many as one user may
        many <- ZIO.foreachPar((1 to 12).toList)(_ => found.upload(transaction)).withParallelism(2)
        _    <-
          found.execute(
            s"UPDATE budget.attachments SET size_bytes = ${1024 * 1024 * 1024 / 10} WHERE transaction_id = '$transaction'"
          )
        full <- found.upload(other, Pdf + "more")
      } yield assertTrue(
        many.count(_.status == 201) == 10,
        many.count(_.status == 409) == 2,
        full.status == 409
      )
    },
    test("files stay with a transaction in the trash, and go when it is gone for good") {
      for {
        found       <- fixture
        transaction <- found.account("A").flatMap(found.transaction(_))
        file        <- found.upload(transaction).map(id)
        old          = found.execute("UPDATE budget.attachments SET created_at = now() - interval '2 days'")
        _           <- old
        _           <- found.anna("DELETE", s"/budget/transactions/$transaction")
        trashed     <- found.anna("GET", s"/budget/attachments/$file")
        _           <- found.attachmentService.removeAbandoned
        kept        <- found.storage.count
        _           <- found.anna("POST", s"/budget/trash/$transaction/restore")
        restored    <- found.anna("GET", s"/budget/attachments/$file")
        _           <- found.anna("DELETE", s"/budget/transactions/$transaction")
        _           <- found.execute("DELETE FROM budget.transaction_trash")
        _           <- found.attachmentService.removeAbandoned
        left        <- found.rows <*> found.storage.count
      } yield assertTrue(
        trashed.status == 404,
        kept == 1,
        restored.body == Pdf,
        left == (0, 0)
      )
    },
    test(
      "when the storage is down, nothing is shown that is not there, and it is cleaned up later"
    ) {
      for {
        found       <- fixture
        transaction <- found.account("A").flatMap(found.transaction(_))
        file        <- found.upload(transaction).map(id)
        _           <- found.storage.setDown(true)
        failed      <- found.upload(transaction)
        unread      <- found.anna("GET", s"/budget/attachments/$file")
        deleted     <- found.anna("DELETE", s"/budget/attachments/$file")
        listed      <- found.anna("GET", s"/budget/attachments?transaction=$transaction")
        _           <- found.attachmentService.removeAbandoned
        waiting     <- found.rows <*> found.storage.count
        _           <- found.storage.setDown(false)
        _           <- found.attachmentService.removeAbandoned
        left        <- found.rows <*> found.storage.count
      } yield assertTrue(
        (failed.status, unread.status, deleted.status) == (503, 503, 204),
        listed.body == "[]",
        waiting == (2, 1),
        left == (0, 0)
      )
    },
    test("an upload that broke off is cleaned up after a day, and not before") {
      for {
        found <- fixture
        insert =
          (age: String) =>
            found.execute(
              s"INSERT INTO budget.attachments (id, owner_id, transaction_id, file_name, media_type, size_bytes, created_at) VALUES (gen_random_uuid(), 'anna', gen_random_uuid(), 'a', 'image/png', 1, now() - interval '$age')"
            )
        _    <- insert("23 hours") *> insert("25 hours")
        _    <- found.attachmentService.removeAbandoned
        left <- found.rows
      } yield assertTrue(left == 1)
    },
    test("without a place for files, they are refused") {
      for {
        server  <- TestApiServer.start()
        anna     = TestUser(server, "anna", "budget:read budget:write")
        account <- anna(
                     "POST",
                     "/budget/accounts",
                     """{"name":"A","kind":"cash","currency":"USD"}"""
                   ).map(id)
        transaction <-
          anna(
            "POST",
            "/budget/transactions",
            s"""{"budgetAccountId":"$account","kind":"expense","amountMinor":5,"date":"2026-01-05","title":"T"}"""
          ).map(id)
        reply <- anna("POST", s"/budget/transactions/$transaction/attachments", Pdf)
      } yield assertTrue(reply.status == 409)
    },
    test("file names and types are taken from what is really there") {
      val rightToLeft = "invoice\u202efdp.exe"
      assertTrue(
        (FileName.cleaned("../../etc/passwd"): String) == ".._.._etc_passwd",
        (FileName.cleaned("a\\b\u0000\r\nc"): String) == "a_bc",
        !FileName.cleaned(rightToLeft).contains("\u202e"),
        (FileName.cleaned(" \t "): String) == "attachment",
        FileName.cleaned("x" * 300).length == 255,
        AttachmentMediaType
          .of(Array(0xff, 0xd8, 0xff).map(_.toByte))
          .contains(AttachmentMediaType.Jpeg),
        AttachmentMediaType
          .of(Array(0x89, 0x50, 0x4e, 0x47, 0x0d, 0x0a, 0x1a, 0x0a).map(_.toByte))
          .contains(AttachmentMediaType.Png),
        AttachmentMediaType.of("RIFF1234WEBP".getBytes).contains(AttachmentMediaType.WebP),
        AttachmentMediaType.of("GIF89a".getBytes).isEmpty
      )
    }
  ) @@ TestAspect.withLiveClock @@ TestAspect.withLiveRandom @@ TestAspect.silentLogging @@
    TestAspect.timeout(1.minute)

}
