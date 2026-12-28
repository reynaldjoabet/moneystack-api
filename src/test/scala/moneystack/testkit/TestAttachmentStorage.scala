package moneystack.testkit

import java.nio.file.Files

import zio.*

import moneystack.attachments.{AttachmentStorage, DirectoryAttachmentStorage}

/**
  * An empty folder for files, which is deleted with the scope.
  */
object TestAttachmentStorage {

  val scoped: RIO[Scope, AttachmentStorage] =
    ZIO
      .acquireRelease(ZIO.attemptBlocking(Files.createTempDirectory("attachments")))(directory =>
        ZIO.attemptBlocking {
          directory.toFile.listFiles.foreach(file => Files.delete(file.toPath))
          Files.delete(directory)
        }.orDie
      )
      .flatMap(DirectoryAttachmentStorage.make)

}
