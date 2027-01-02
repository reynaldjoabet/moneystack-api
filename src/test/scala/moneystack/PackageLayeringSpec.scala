package moneystack

import java.nio.file.{Files, Paths}

import scala.jdk.StreamConverters.*

import munit.FunSuite

/**
  * Enforces the package dependency layering documented in `README.md`: a package may depend on its
  * own layer or layers below it, never upward.
  */
class PackageLayeringSpec extends FunSuite {

  private enum Layer(val rank: Int) derives CanEqual {

    case Root           extends Layer(0)
    case Job            extends Layer(1)
    case HttpRoutes     extends Layer(2)
    case HttpMiddleware extends Layer(3)
    case HttpError      extends Layer(4)
    case Service        extends Layer(5)
    case HttpDto        extends Layer(6) // http.request, http.response, http.JsonBody
    case Repository     extends Layer(7)
    case Config         extends Layer(8)
    case Client         extends Layer(9)
    case Attachments    extends Layer(10)
    case Infra          extends Layer(11)
    case Model          extends Layer(12)

  }

  private def classify(pkg: String): Option[Layer] =
    if (pkg == "moneystack") Some(Layer.Root)
    else if (pkg.startsWith("moneystack.job")) Some(Layer.Job)
    else if (pkg.startsWith("moneystack.http.routes")) Some(Layer.HttpRoutes)
    else if (pkg.startsWith("moneystack.http.middleware")) Some(Layer.HttpMiddleware)
    else if (pkg.startsWith("moneystack.http.error")) Some(Layer.HttpError)
    else if (
      pkg.startsWith("moneystack.http.request") || pkg.startsWith("moneystack.http.response")
    )
      Some(Layer.HttpDto)
    else if (pkg == "moneystack.http") Some(Layer.HttpDto)
    else if (pkg.startsWith("moneystack.service")) Some(Layer.Service)
    else if (pkg.startsWith("moneystack.repository")) Some(Layer.Repository)
    else if (pkg.startsWith("moneystack.config")) Some(Layer.Config)
    else if (pkg.startsWith("moneystack.client")) Some(Layer.Client)
    else if (pkg.startsWith("moneystack.attachments")) Some(Layer.Attachments)
    else if (pkg.startsWith("moneystack.infra")) Some(Layer.Infra)
    else if (pkg.startsWith("moneystack.model")) Some(Layer.Model)
    else None

  /**
    * Whether `from` may import `target` (target's full import path under `moneystack.*`).
    */
  private def isAllowed(from: Layer, targetImport: String, targetLayer: Layer): Boolean =
    if (from == targetLayer) true
    else if (from == Layer.Job && targetImport == "moneystack.Main") true
    else if (from == Layer.Job)
      targetLayer.rank >= Layer.Service.rank && targetLayer != Layer.HttpDto
    else if (from == Layer.Service)
      // A service works for jobs too, so it knows nothing about requests, answers and their JSON
      from.rank < targetLayer.rank && targetLayer != Layer.HttpDto
    else if (from == Layer.HttpDto)
      targetLayer == Layer.Model || targetImport.startsWith("moneystack.client.banks")
    else if (from == Layer.HttpMiddleware)
      targetLayer == Layer.Repository || targetLayer == Layer.Config || targetLayer == Layer.Model
    else if (from == Layer.HttpError)
      targetLayer == Layer.Model
    else if (from == Layer.Repository)
      targetLayer == Layer.Model
    else if (from == Layer.Config)
      targetLayer == Layer.Client || targetLayer == Layer.Model
    else if (from == Layer.Client)
      targetLayer == Layer.Attachments || targetLayer == Layer.Infra || targetLayer == Layer.Model
    else if (from == Layer.Attachments)
      targetLayer == Layer.Model
    else if (from == Layer.Infra || from == Layer.Model)
      false
    else
      from.rank < targetLayer.rank

  private val PackageRegex = """^package\s+(moneystack(?:\.[a-z0-9_]+)*)""".r
  private val ImportRegex  = """^import\s+(moneystack(?:\.[A-Za-z0-9_]+)+)""".r

  private def extractPackage(lines: List[String]): Option[String] =
    lines.collectFirst { case PackageRegex(pkg) => pkg.nn }

  // A name such as `moneystack.model.Title` in the code, which needs no import
  private val FullNameRegex = """\bmoneystack(?:\.[a-z0-9_]+)+\.[A-Z][A-Za-z0-9_]*""".r

  private def isCode(line: String): Boolean =
    !List("import ", "package ", "*", "/*", "//").exists(line.startsWith)

  private def extractImports(lines: List[String]): List[String] = {
    val trimmed = lines.map(_.trim)
    trimmed.collect { case ImportRegex(imp) => imp.nn } ++
      trimmed.filter(isCode).flatMap(FullNameRegex.findAllIn(_))
  }

  private def targetPackageOf(imp: String): String = {
    val parts = imp.split("\\.").toList
    // Strip trailing class/member/wildcard segments (starting with uppercase or _ / *)
    parts.takeWhile(segment => segment.nonEmpty && segment.head.isLower).mkString(".")
  }

  test("every main source file obeys the downward-only package layering rules") {
    val root  = Paths.get("src/main/scala/moneystack")
    val files = Files
      .walk(root)
      .toScala(List)
      .filter(p => Files.isRegularFile(p) && p.toString.endsWith(".scala"))
      .sorted

    assert(files.nonEmpty, "Expected Scala source files under src/main/scala/moneystack")

    val violations = for {
      file <- files
      lines = Files.readAllLines(file).toArray(Array.empty[String]).toList
      pkg  <- extractPackage(lines).toList
      from <- classify(pkg).toList
      imp  <- extractImports(lines)
      toPkg = targetPackageOf(imp)
      to   <- classify(toPkg).toList
      if !isAllowed(from, imp, to)
    } yield s"${root.relativize(file)} ($from) -> $imp ($to)"

    assertEquals(
      violations,
      Nil,
      s"Package layering violations found:\n${violations.mkString("\n")}"
    )
  }

}
