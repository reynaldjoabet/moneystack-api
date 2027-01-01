import sbt._

object Dependencies {

  private object Version {

    // The same as in zio-http-resource-server
    val accp   = "2.6.0"
    val magnum = "2.0.0"

    val jsoniter = "2.46.0"
    // The same as the iron that zio-http-resource-server brings
    val iron = "3.4.1"
    val cats = "2.13.0"
    val zio  = "2.2.0"

    // The same as in deploy/migrations/job.yaml
    val flyway = "13.15.0"

  }

  // The codec macros run at compile time. Only the generated codecs need to ship with the application.
  lazy val jsonModules = Seq(
    "com.github.plokhotnyuk.jsoniter-scala" %% "jsoniter-scala-core"   % Version.jsoniter,
    "com.github.plokhotnyuk.jsoniter-scala" %% "jsoniter-scala-macros" % Version.jsoniter % Provided,
    "io.github.iltotore"                    %% "iron-jsoniter"         % Version.iron
  )

  // All on the same release. The resource server brings ZIO too, and sbt takes the newer of the two
  lazy val zioModules = Seq(
    "dev.zio" %% "zio"          % Version.zio,
    "dev.zio" %% "zio-streams"  % Version.zio,
    "dev.zio" %% "zio-test"     % Version.zio % Test,
    "dev.zio" %% "zio-test-sbt" % Version.zio % Test
  )

  // For the ledger and the budget: steps over a list that stop at the first error (`traverse`, `foldLeftM`)
  lazy val catsCore = "org.typelevel" %% "cats-core" % Version.cats

  // Arrays of PostgreSQL, for `= ANY(?)`
  lazy val magnumPg = "com.augustnagro" %% "magnumpg" % Version.magnum

  // Makes the tables when the server starts in development. In production the job does it, with Flyway's own image
  lazy val flyway = "org.flywaydb" % "flyway-database-postgresql" % Version.flyway

  // Checks ES256 and PS256 signatures in native code. Security relevant: keep it up to date. A jar holds the library
  // of one platform, so the resource server cannot bring it. This is the one of this computer, for `run` and the tests
  lazy val nativeCrypto = nativeCryptoFor(
    (sys.props("os.name"), sys.props("os.arch")) match {
      case (os, "aarch64") if os.startsWith("Mac") => "osx-aarch_64"
      case (_, "aarch64")                          => "linux-aarch_64"
      case _                                       => "linux-x86_64"
    }
  )

  // The Docker image has another one for each processor, by Docker's name for it
  lazy val nativeCryptoOfImage = Map(
    "amd64" -> nativeCryptoFor("linux-x86_64"),
    "arm64" -> nativeCryptoFor("linux-aarch_64")
  )

  private def nativeCryptoFor(platform: String) =
    ("software.amazon.cryptools" % "AmazonCorrettoCryptoProvider" % Version.accp).classifier(
      platform
    )

}
