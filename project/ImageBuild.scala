import com.typesafe.sbt.packager.docker.CmdLike
import com.typesafe.sbt.packager.docker.DockerPlugin.autoImport._
import com.typesafe.sbt.packager.universal.UniversalPlugin.autoImport._
import sbt._
import sbt.Keys._
import Dependencies.{nativeCrypto, nativeCryptoOfImage}

/**
  * The Docker image.
  */
object ImageBuild {

  // The native crypto of the image. Not on the classpath of the server here, because the jars of two processors cannot be
  // on one classpath
  private lazy val ImageCrypto = Configuration.of("ImageCrypto", "image-crypto").hide

  // The image is described in `Dockerfile`. `Docker/publishLocal` builds it for the processor of this computer, and
  // `Docker/publish` builds it for both and sends it to the registry
  lazy val imageSettings = Seq(
    ivyConfigurations    += ImageCrypto,
    libraryDependencies ++= nativeCryptoOfImage.values.map(_ % ImageCrypto).toSeq,
    // The same as in deploy/image/kustomization.yaml
    dockerRepository := Some(
      sys.env.get("DOCKER_REGISTRY").filter(_.nonEmpty).getOrElse("registry.example.com")
    ),
    dockerBuildxPlatforms := nativeCryptoOfImage.keys.map(processor => s"linux/$processor").toSeq,
    dockerBuildOptions   ++= Seq(
      s"--build-arg=VERSION=${version.value}",
      // The stage with the security updates, which Docker would otherwise keep from the first time
      "--no-cache-filter=system"
    ),
    dockerCommands := {
      val dockerfile = IO.read(baseDirectory.value / "Dockerfile")
      Seq(new CmdLike { def makeContent: String = dockerfile })
    },
    // Only to tell the plugin what the Dockerfile exposes: it warns about an image without ports
    dockerExposedPorts := Seq(8080, 9464),
    // The Dockerfile makes the layers, so the plugin does not have to sort the files
    Docker / dockerGroupLayers := PartialFunction.empty,
    // The files for the `COPY`s of the Dockerfile
    Docker / mappings := {
      val converter = fileConverter.value
      val ownJar    = (Compile / packageBin).value
      val crypto    = nativeCryptoOfImage.toSeq.map { case (processor, module) =>
        val classifier = module.explicitArtifacts.flatMap(_.classifier).mkString
        val jars       = update.value
          .select(configurationFilter(ImageCrypto.name))
          .filter(_.getName.endsWith(s"-$classifier.jar"))
        jars match {
          case Seq(jar) =>
            converter.toVirtualFile(jar.toPath) -> s"crypto/$processor/${jar.getName}"
          case _ => sys.error(s"Expected one jar of the native crypto for $processor, found $jars")
        }
      }
      val jars = (Universal / mappings).value.collect {
        case (jar, path) if jar == ownJar                                                => jar -> s"app/${path.stripPrefix("lib/")}"
        case (jar, path) if path.startsWith("lib/") && !path.contains(nativeCrypto.name) =>
          jar -> s"libs/${path.stripPrefix("lib/")}"
      }
      val migrations = ((Compile / resourceDirectory).value / "db" / "migration" ** "*.sql")
        .get()
        .map(file => converter.toVirtualFile(file.toPath) -> s"migrations/${file.getName}")
      jars ++ crypto ++ migrations
    },
    // sbt doesn't remove what an earlier build left in this folder, and the server loads every jar in `lib`. Without
    // this an image can have two versions of a library, such as an old one of the server that checks the tokens
    Docker / stage := Def.uncached {
      val stageDirectory = (Docker / stage).value
      val wantedPaths    = (Docker / mappings).value.map { case (_, path) => path }.toSet
      val leftOverFiles  = Seq("libs", "app", "crypto", "migrations")
        .flatMap(folder => (stageDirectory / folder).allPaths.get())
        .filter(file =>
          file.isFile && !IO.relativize(stageDirectory, file).exists(wantedPaths.contains)
        )
      if (leftOverFiles.nonEmpty)
        streams.value.log.info(
          s"Removed from the image: ${leftOverFiles.map(_.getName).sorted.mkString(", ")}"
        )
      IO.delete(leftOverFiles)
      stageDirectory
    }
  )

}
