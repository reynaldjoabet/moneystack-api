package moneystack.job

import zio.*

import moneystack.Main
import resourceserver.config.SettingReader
import resourceserver.infra.LogContext

/**
  * A program that does one thing, and ends when that is done, with status 1 if that failed or if a
  * setting is wrong. Not a part of the server: with a process and a database user of its own, it
  * can reach the internet without being able to reach what customers have.
  *
  * @param settings
  *   all of them are read, and every mistake is reported, before anything else happens
  */
abstract class JobApp[C](settings: Config[C]) extends ZIOAppDefault {

  def work(config: C): RIO[Scope, Unit]

  // The same log lines as the server
  final override val bootstrap: ZLayer[ZIOAppArgs, Any, Any] = Main.bootstrap

  // Otherwise it waits forever for what does not end
  final override def gracefulShutdownTimeout: Duration = 10.seconds

  final def run: ZIO[Any, Any, Any] =
    ConfigProvider
      .fromEnv()
      .load(settings)
      .foldZIO(
        error =>
          ZIO.foreachDiscard(SettingReader.describeErrors(error))((name, problem) =>
            ZIO.logError("Setting refused") @@
              LogContext.details("setting" -> name, "problem" -> problem)
          ) *> exit(ExitCode.failure),
        config =>
          ZIO
            .scoped(work(config))
            .catchAllCause(cause =>
              ZIO.logErrorCause("The job failed", cause) *> exit(ExitCode.failure)
            )
      )

}
