import Dependencies._
import ImageBuild._

ThisBuild / scalaVersion     := "3.9.0"
ThisBuild / version          := "0.1.0-SNAPSHOT"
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
    libraryDependencies  += "moneystack" %% "zio-http-resource-server" % "0.1.2-SNAPSHOT" % "compile->compile;test->test",
    libraryDependencies ++= Seq(catsCore, magnumPg, nativeCrypto),
    Compile / mainClass  := Some("moneystack.Main"),
    // A JVM of their own, so that Testcontainers removes its container when the tests end
    Test / fork := true,
    // The native crypto library. Without this, Java warns about it, and a later version will refuse it
    Test / javaOptions += "--enable-native-access=ALL-UNNAMED"
  )

// See https://www.scala-sbt.org/1.x/docs/Using-Sonatype.html for instructions on how to publish to Sonatype.
