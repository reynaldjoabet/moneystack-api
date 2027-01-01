import Dependencies._
import ImageBuild._

ThisBuild / scalaVersion     := "3.9.0"
ThisBuild / version          := sys.env.getOrElse("RELEASE_VERSION", "0.1.0-SNAPSHOT")
ThisBuild / organization     := "moneystack"
ThisBuild / organizationName := "MoneyStack"

ThisBuild / scalacOptions := Seq(
  "-encoding",
  "UTF-8",
  "-no-indent",
  "-deprecation",
  "-feature",
  "-unchecked",
  "-Werror",
  "-Wunused:all",
  "-Wvalue-discard",
  "-Wnonunit-statement",
  "-language:strictEquality",
  "-Xcheck-macros",
  "-Wsafe-init",
  "-Yexplicit-nulls"
)

lazy val root = (project in file("."))
  .enablePlugins(JavaAppPackaging, DockerPlugin)
  .settings(
    imageSettings,
    name := "moneystack-api",
    // Checks access tokens and DPoP proofs, and runs the server around our API. It brings ZIO, zio-http and the other
    // libraries. `sbt --client publishLocal` in the project zio-http-resource-server puts it on this computer
    // The last part: our code uses its code, and our tests also use its test kit
    libraryDependencies  += "moneystack" %% "zio-http-resource-server" % "0.1.0" % "compile->compile;test->test",
    libraryDependencies ++= Seq(
      catsCore,
      flyway,
      magnumPg,
      nativeCrypto
    ) ++ zioModules ++ jsonModules,
    Compile / mainClass := Some("moneystack.Main"),
    // A JVM of their own, so that Testcontainers removes its container when the tests end
    Test / fork := true,
    // All in one JVM, with one PostgreSQL. By default sbt splits them over two JVMs, each with a PostgreSQL. That saves
    // a few of 55 seconds, but then the database is sometimes slower than the server allows, and tests fail with a 503.
    // ZIO runs the tests at the same time within the JVM. `HeavySuite` also needs this
    Test / testTopology := TestTopology.subprojectExclusive,
    // The native crypto library. Without this, Java warns about it, and a later version will refuse it
    Test / javaOptions += "--enable-native-access=ALL-UNNAMED",
    // As in the Dockerfile. TlsVersionSpec tests it
    Test / javaOptions += "-Djdk.tls.client.protocols=TLSv1.3"
  )

// Measures the running server and single calculations. Not part of the application, see bench/README.md
lazy val bench = (project in file("bench"))
  // The test kit starts the server and its database, and makes the tokens and proofs
  .dependsOn(root % "compile->test")
  .enablePlugins(JmhPlugin)
  .settings(
    name           := "moneystack-api-bench",
    publish / skip := true,
    // A JVM of its own, in the folder of the application, where the test kit finds the migrations
    run / fork          := true,
    run / baseDirectory := (root / baseDirectory).value,
    // Large enough that the garbage collector is not what is measured, and the same on every computer
    run / javaOptions ++= Seq("-Xms2g", "-Xmx2g", "--enable-native-access=ALL-UNNAMED"),
    Jmh / javaOptions  += "--enable-native-access=ALL-UNNAMED"
  )
