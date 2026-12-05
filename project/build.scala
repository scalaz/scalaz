import GenTypeClass.*
import com.jsuereth.sbtpgp.SbtPgp.autoImport.PgpKeys.publishLocalSigned
import com.jsuereth.sbtpgp.SbtPgp.autoImport.PgpKeys.publishSigned
import java.awt.Desktop
import org.scalajs.sbtplugin.ScalaJSPlugin.autoImport.*
import sbt.*
import sbt.Keys.*
import sbtrelease.ReleasePlugin.autoImport.*
import sbtrelease.ReleaseStateTransformations.*
import sbtrelease.Utilities.*

object build {
  type Sett = Def.Setting[?]

  lazy val publishSignedArtifacts = ReleaseStep(
    action = st => {
      val extracted = st.extract
      val ref = extracted.get(thisProjectRef)
      extracted.runAggregated(ref / (Global / publishSigned), st)
    },
    check = st => {
      // getPublishTo fails if no publish repository is set up.
      val ex = st.extract
      val ref = ex.get(thisProjectRef)
      val (newState, value) = ex.runTask(ref / (Global / publishTo), st)
      Classpaths.getPublishTo(value)
      newState
    },
    enableCrossBuild = true
  )

  private def gitHash(): String = sys.process.Process("git rev-parse HEAD").lazyLines_!.head

  private val tagName = Def.setting{
    s"v${if (releaseUseGlobalVersion.value) (ThisBuild / version).value else version.value}"
  }
  private val tagOrHash = Def.setting{
    if(isSnapshot.value) gitHash() else tagName.value
  }

  private val wasmSetting: Def.SettingsDefinition = (
    if (sys.props.isDefinedAt("scala_js_wasm")) {
      println("enable wasm")
      Def.settings(
        scalaJSLinkerConfig ~= (_.withESFeatures(
          _.withUseWebAssembly(true).withESVersion(org.scalajs.linker.interface.ESVersion.ES2022)
        ).withModuleKind(ModuleKind.ESModule)),
        jsEnv := Def.uncached {
          import org.scalajs.jsenv.nodejs.NodeJSEnv
          val config = NodeJSEnv.Config()
            .withArgs(List(
              "--experimental-wasm-exnref",
            ))
          new NodeJSEnv(config)
        },
      )
    } else {
      Def.settings()
    }
  )

  val scalajsProjectSettings = Def.settings(
    wasmSetting,
    scalacOptions += {
      val a = (LocalRootProject / baseDirectory).value.toURI.toString
      val g = "https://raw.githubusercontent.com/scalaz/scalaz/" + tagOrHash.value

      val key = CrossVersion.partialVersion(scalaVersion.value) match {
        case Some((3, _)) =>
          "-scalajs-mapSourceURI"
        case _ =>
          "-P:scalajs:mapSourceURI"
      }
      s"${key}:$a->$g/"
    }
  )

  lazy val notPublish = Seq(
    publishArtifact := false,
    publish := {},
    publishLocal := {},
    publishSigned := {},
    publishLocalSigned := {}
  )

  val unusedWarnOptions = Def.setting {
    Seq("-Ywarn-unused:imports")
  }

  val Scala213 = "2.13.18"
  val Scala3 = sys.props.getOrElse("scalaz_scala3_version", "3.9.0")

  val buildInfoPackageName = "scalaz"

  lazy val unmanagedSourcePathSettings: Seq[Sett] = Def.settings(
    Seq(Compile, Test).map { scope =>
      (scope / unmanagedSourceDirectories) += {
        val base = projectMatrixBaseDirectory.value / "src" / Defaults.nameForSrc(scope.name)
        val dir = scalaBinaryVersion.value match {
          case "2.13" =>
            "scala-2"
          case "3" =>
            "scala-3"
        }
        (base / dir).getAbsoluteFile
      }
    },
  )

  lazy val standardSettings: Seq[Sett] = Def.settings(
    organization := "org.scalaz",
    scalacOptions ++= Seq(
      "-deprecation",
      "-encoding", "UTF-8",
      "-feature",
      "-unchecked"
    ),
    scalacOptions ++= {
      scalaBinaryVersion.value match {
        case "3" =>
          Seq(
            "-Wconf:msg=it should not be used as infix operator:error",
            "-Wconf:msg=Illegal literal:error",
          )
        case "2.13" =>
          Nil
      }
    },
    Compile / scalacOptions ++= {
      scalaBinaryVersion.value match {
        case "2.13" =>
          Seq("-Wperformance")
        case _ =>
          Nil
      }
    },
    scalacOptions ++= {
      if (scalaVersion.value.startsWith("3.3")) {
        Seq("-Ykind-projector")
      } else if (scalaBinaryVersion.value == "3") {
        Seq("-Xkind-projector")
      } else {
        Nil
      }
    },
    scalacOptions ++= {
      val common = "implicitConversions,existentials"
      CrossVersion.partialVersion(scalaVersion.value) match {
        case Some((0 | 3, _)) =>
          Seq(
            "-Wconf:msg=Implicit parameters should be provided with a:error",
            s"-language:$common",
          )
        case _ =>
          Seq(
            "-Xsource:3-cross",
            "-Xlint:_,-type-parameter-shadow,-missing-interpolator",
            "-Ywarn-dead-code",
            "-Ywarn-numeric-widen",
            "-Ywarn-value-discard",
            "-Xlint:adapted-args",
            s"-language:$common",
          ) ++ unusedWarnOptions.value
      }
    },
    Seq(Compile, Test).flatMap(c =>
      (c / console / scalacOptions) --= unusedWarnOptions.value
    ),

    (Compile / doc / scalacOptions) ++= {
      val tag = tagOrHash.value
      val base = (LocalRootProject / baseDirectory).value.getAbsolutePath

      scalaBinaryVersion.value match {
        case "3" =>
          Seq(
            "-source-links:github://scalaz/scalaz",
            "-revision",
            tag,
          )
        case "2.13" =>
          Seq(
            "-sourcepath",
            base,
            "-doc-source-url",
            "https://github.com/scalaz/scalaz/tree/" + tag + "€{FILE_PATH}.scala",
          )
      }
    },

    // retronym: I was seeing intermittent heap exhaustion in scalacheck based tests, so opting for determinism.
    Test / parallelExecution := false,
    genTypeClasses := {
      val s = streams.value
      typeClasses.value.flatMap { tc =>
        projectMatrixBaseDirectory.?.value.map { p =>
          val base = p / "src" / "main"
          val dir = base / "scala"
          val scala2dir = base / "scala-2"
          val scala3dir = base / "scala-3"
          val t = typeclassSource(tc)

          List(
            t.sources.map(_.createOrUpdate(dir, s.log)),
            t.scala2sources.map(_.createOrUpdate(scala2dir, s.log)),
            t.scala3sources.map(_.createOrUpdate(scala3dir, s.log)),
          ).flatten
        }.toSeq.flatten
      }
    },
    checkGenTypeClasses := {
      val classes = genTypeClasses.value
      if(classes.exists(_._1 != FileStatus.NoChange))
        sys.error(classes.groupBy(_._1).view.filterKeys(_ != FileStatus.NoChange).mapValues(_.map(_._2)).toMap.toString)
    },
    typeClasses := Seq(),
    genToSyntax := {
      val tcs = typeClasses.value
      val objects = tcs.map(tc => s"object ${ScalazUtil.initLower(tc.name)} extends To${tc.name}Syntax").mkString("\n")
      val all = "object all extends " + tcs.map(tc => s"To${tc.name}Syntax").mkString(" with ")
      objects + "\n\n" + all
    },
    typeClassTree := {
      typeClasses.value.map(_.doc).mkString("\n")
    },

    (Compile / showDoc) := {
      val _ = (Compile / doc).value
      val out = (Compile / doc / target).value
      val index = out / "index.html"
      if (index.exists()) Desktop.getDesktop.open(out / "index.html")
    },

    publishTo := localStaging.value,
    Test / publishArtifact := false,

    // adapted from sbt-release defaults
    // (performs `publish-signed` instead of `publish`)
    releaseProcess := Seq[ReleaseStep](
      checkSnapshotDependencies,
      inquireVersions,
      runTest,
      setReleaseVersion,
      commitReleaseVersion,
      tagRelease,
      publishSignedArtifacts,
      releaseStepCommandAndRemaining("sonaRelease"),
      setNextVersion,
      commitNextVersion,
      pushChanges
    ),
    releaseTagName := tagName.value,
    pomIncludeRepository := {
      x => false
    },
    scmInfo := Some(ScmInfo(
      browseUrl = uri("https://github.com/scalaz/scalaz"),
      connection = "scm:git:git@github.com:scalaz/scalaz.git"
    )),
    pomExtra := (
      <url>http://scalaz.org</url>
      <licenses>
        <license>
          <name>BSD-style</name>
          <url>https://opensource.org/licenses/BSD-3-Clause</url>
          <distribution>repo</distribution>
        </license>
      </licenses>
      <developers>
        {
        Seq(
          ("runarorama", "Runar Bjarnason"),
          ("pchiusano", "Paul Chiusano"),
          ("tonymorris", "Tony Morris"),
          ("retronym", "Jason Zaugg"),
          ("ekmett", "Edward Kmett"),
          ("alexeyr", "Alexey Romanov"),
          ("copumpkin", "Daniel Peebles"),
          ("rwallace", "Richard Wallace"),
          ("nuttycom", "Kris Nuttycombe"),
          ("larsrh", "Lars Hupel")
        ).map {
          case (id, name) =>
            <developer>
              <id>{id}</id>
              <name>{name}</name>
              <url>https://github.com/{id}</url>
            </developer>
        }
      }
      </developers>
    ),  

    licenseFile := {
      val LICENSE_txt = (ThisBuild / baseDirectory).value / "LICENSE.txt"
      if (!LICENSE_txt.exists()) sys.error(s"cannot find license file at $LICENSE_txt")
      fileConverter.value.toVirtualFile(LICENSE_txt.toPath)
    },
    // kind-projector plugin
    libraryDependencies ++= PartialFunction.condOpt(CrossVersion.partialVersion(scalaVersion.value)) {
      case Some((2, _)) =>
        Seq(
          compilerPlugin(("org.typelevel" % "kind-projector" % "0.13.4").cross(CrossVersion.full))
        )
    }.toList.flatten
  ) ++ Seq(packageBin, packageDoc, packageSrc).flatMap {
    // include LICENSE.txt in all packaged artifacts
    Project.inTask(_)(Seq((Compile / mappings) += licenseFile.value -> "LICENSE"))
  }

  private def platformSrcDirSetting(d: String) =
    Seq(Compile, Test).map { x =>
      x / unmanagedSourceDirectories += {
        (projectMatrixBaseDirectory.value / d / "src" / Defaults.nameForSrc(x.name) / "scala").getAbsoluteFile
      }
    }

  val jvmSettings = Def.settings(
    platformSrcDirSetting("jvm"),
  )

  val jsSettings = Def.settings(
    platformSrcDirSetting("js"),
  )

  val nativeSettings = Def.settings(
    platformSrcDirSetting("native"),
  )

  val jvm_js_settings = Seq(
    scalacOptions ++= {
      if (scalaVersion.value.startsWith("3.3.")) {
        Seq(
          "-Yfuture-lazy-vals",
          "-release:11",
        )
      } else if (scalaBinaryVersion.value == "3") {
        Nil
      } else {
        Seq(
          "-release:8",
        )
      }
    },
    (Compile / unmanagedSourceDirectories) += {
      (projectMatrixBaseDirectory.value / "jvm_js/src/main/scala/").getAbsoluteFile
    }
  )

  @transient
  lazy val licenseFile = settingKey[HashedVirtualFileRef]("The license file to include in packaged artifacts")

  @transient
  lazy val genTypeClasses = taskKey[Seq[(FileStatus, File)]]("")

  @transient
  lazy val typeClasses = taskKey[Seq[TypeClass]]("")

  @transient
  lazy val genToSyntax = taskKey[String]("")

  @transient
  lazy val showDoc = taskKey[Unit]("")

  @transient
  lazy val typeClassTree = taskKey[String]("Generates scaladoc formatted tree of type classes.")

  @transient
  lazy val checkGenTypeClasses = taskKey[Unit]("")

}

// vim: expandtab:ts=2:sw=2
