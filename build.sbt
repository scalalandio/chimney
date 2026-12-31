import com.jsuereth.sbtpgp.PgpKeys.publishSigned
import com.typesafe.tools.mima.core.{Problem, ProblemFilters}
import commandmatrix.extra.*
import sbtprotoc.ProtocPlugin.ProtobufConfig
import scoverage.ScoverageKeys.coverageScalacPluginVersion

// Used to configure the build so that it would format on compile during development but not on CI.
lazy val isCI = sys.env.get("CI").contains("true")
ThisBuild / scalafmtOnCompile := !isCI

// sbt 2.x promotes dependency eviction conflicts to hard errors by default (sbt 1.x defaulted to a warning). One such
// conflict is benign here: on Scala Native, cats-laws (Test) pulls scalacheck -> scala-native test-interface 0.5.8,
// while chimney uses 0.5.12 - a compatible 0.5.x upgrade sbt resolves to 0.5.12. Restore the sbt 1.x warn level.
ThisBuild / evictionErrorLevel := Level.Warn

// Used to publish snapshots to Maven Central, and to resolve them: we test against snapshots of our dependencies (e.g.
// Hearth, Kindlings) before they are released, so this resolver is permanent. Releasing against a snapshot dependency
// is prevented by `checkNoSnapshotDependencies` below instead.
val mavenCentralSnapshots = "Maven Central Snapshots" at "https://central.sonatype.com/repository/maven-snapshots"
Global / resolvers += mavenCentralSnapshots

// TODO: remove this once we have a release of Scala 2.13.17
Global / resolvers += "scala-integration" at "https://scala-ci.typesafe.com/artifactory/scala-integration/"

// Versions:
//
// `versions` (publish/dependency versions + the `fold` helper) and `dev` (IDE dev settings) are defined as objects in
// project/BuildVersions.scala. Under sbt 1.x they were `val ... = new { ... }` in build.sbt, but sbt 2.x compiles
// build.sbt with Scala 3, which hides an anonymous object's members and does not bring build.sbt-local objects into
// the settings scope - so they were moved to project/*.scala, where they are real objects on the meta-build classpath
// and remain referenceable here unqualified (`versions.scala3`, `dev.idePlatform`, ...).

// Common settings:

Global / excludeLintKeys += git.useGitDescribe
Global / excludeLintKeys += ideSkipProject
val only1VersionInIDE =
  // For the platform we are working with, show only the project for the Scala version we are working with.
  MatrixAction
    .ForPlatform(dev.idePlatform)
    .Configure(
      _.settings(
        ideSkipProject := !dev.isIdeScala(scalaVersion.value),
        bspEnabled := dev.isIdeScala(scalaVersion.value),
        scalafmtOnCompile := !isCI
      )
    ) +:
    // Do not show in IDE and BSP projects for the platform we are not working with.
    versions.platforms.filterNot(dev.isIdePlatform).map { platform =>
      MatrixAction
        .ForPlatform(platform)
        .Configure(_.settings(ideSkipProject := true, bspEnabled := false, scalafmtOnCompile := false))
    }

val settings = Seq(
  git.useGitDescribe := true,
  git.uncommittedSignifier := None,
  scalacOptions ++= versions.fold(scalaVersion.value)(
    for3 = Seq(
      // format: off
      "-encoding", "UTF-8",
      "-release", "17", // Chimney 2.x baseline: Scala 3 artifacts target JDK 17+ (Hearth itself requires JDK 11+)
      // "-rewrite", // in tests removes case classe used for error message testing
      // "-source", "3.3-migration",
      // format: on
      "-unchecked",
      "-deprecation",
      "-explain",
      "-explain-types",
      "-feature",
      "-no-indent",
      "-Wconf:msg=Unreachable case:s", // suppress fake (?) errors in internal.compiletime
      "-Wconf:msg=Missing symbol position:s", // suppress warning https://github.com/scala/scala3/issues/21672
      "-Wconf:msg=Skipping coverage instrumentation:s", // Scala 3.9+ warns about large method bodies; not actionable for macro-generated code
      "-Wconf:msg=Implicit parameters should be provided with a `using` clause:s", // we're not rewriting this, since we are still cross-compiling with 2.13
      "-Wconf:msg=The syntax `<function> _` is no longer supported:s", // we're not rewriting this, since we are still cross-compiling with 2.13
      "-Wconf:msg=The trailing ` _` for eta-expansion is unnecessary:s", // Scala 3.8 wording of the warning above
      "-Wconf:msg=uninitialized.:s", // we're not rewriting this, since we are still cross-compiling with 2.13
      "-Wnonunit-statement",
      // "-Wunused:imports", // import x.Underlying as X is marked as unused even though it is! probably one of https://github.com/scala/scala3/issues/: #18564, #19252, #19657, #19912
      "-Wunused:privates",
      // "-Wunused:locals",
      "-Wunused:explicits",
      "-Wunused:implicits",
      "-Wunused:params",
      "-Wvalue-discard",
      "-Werror", // -Xfatal-warnings is a deprecated alias since Scala 3.8
      "-Xcheck-macros",
      "-Xkind-projector:underscores",
      "Yimplicit-to-given"
    ),
    for2_13 = Seq(
      // format: off
      "-encoding", "UTF-8",
      "-release", "11", // Chimney 2.x baseline: Scala 2.13 artifacts target JDK 11+ (Hearth built-ins emit JDK 9+ APIs like java.util.Map.entry - documented upstream since hearth#330)
      // format: on
      "-unchecked",
      "-deprecation",
      "-explaintypes",
      "-feature",
      "-language:higherKinds",
      "-Wconf:origin=scala.collection.compat.*:s", // type aliases without which 2.12 fail compilation but 2.13/3 doesn't need them
      "-Wconf:cat=scala3-migration:s", // silence mainly issues with -Xsource:3 and private case class constructors
      "-Wconf:cat=deprecation&origin=io.scalaland.chimney.*:s", // we want to be able to deprecate APIs and test them while they're deprecated
      "-Wconf:msg=The outer reference in this type test cannot be checked at run time:s", // suppress fake(?) errors in internal.compiletime (adding origin breaks this suppression)
      "-Wconf:src=io/scalaland/chimney/cats/package.scala:s", // silence package object inheritance deprecation
      "-Wconf:msg=discarding unmoored doc comment:s", // silence errors when scaladoc cannot comprehend nested vals
      "-Wconf:msg=Could not find any member to link for:s", // since errors when scaladoc cannot link to stdlib types or nested types
      "-Wconf:msg=Variable .+ undefined in comment for:s", // silence errors when there we're showing a buggy Expr in scaladoc comment
      "-Wconf:msg=a type was inferred to be kind-polymorphic `Nothing` to conform to:s", // silence warn that appeared after updating to Scala 2.13.18
      "-Wunused:patvars",
      "-Wunused:nowarn", // sbt-tpolecat enables it, and the macro code using Scala 2 cross-quotes has to compile with it
      "-Xfatal-warnings",
      "-Xlint:adapted-args",
      "-Xlint:delayedinit-select",
      "-Xlint:doc-detached",
      "-Xlint:inaccessible",
      "-Xlint:infer-any",
      "-Xlint:nullary-unit",
      "-Xlint:option-implicit",
      "-Xlint:package-object-classes",
      "-Xlint:poly-implicit-overload",
      "-Xlint:private-shadow",
      "-Xlint:stars-align",
      "-Xlint:type-parameter-shadow",
      "-Xsource:3",
      "-Xsource-features:eta-expand-always", // silence warn that appears since 2.13.17
      "-Ywarn-dead-code",
      "-Ywarn-numeric-widen",
      "-Ywarn-unused:locals",
      "-Ywarn-unused:imports",
      "-Ywarn-macros:after",
      "-Ytasty-reader"
    )
  ),
  Test / compile / scalacOptions ++= versions.fold(scalaVersion.value)(
    for3 = Seq(
      "-Wconf:msg=unused local definition:s", // silence warn that appears since 3.3.7
      "-Wconf:msg=with as a type operator has been deprecated:s" // silence deprecation of `with` in Scala 3.4+
    ),
    for2_13 = Seq(
      // Combined with -Ywarn-macros:after it checks the macro-generated code: users with sbt-tpolecat have it enabled
      // and the warnings have no position, so they cannot @nowarn them (https://github.com/scalalandio/chimney/issues/966)
      "-Wunused:params"
    )
  ),
  Compile / doc / scalacOptions ++= versions.fold(scalaVersion.value)(
    for3 = Seq("-Ygenerate-inkuire"), // type-based search for Scala 3, this option cannot go into compile
    for2_13 = Seq.empty
  ),
  Compile / console / scalacOptions --= Seq("-Ywarn-unused:imports", "-Xfatal-warnings", "-Werror"),
  // NOTE: the empties are typed `Seq.empty[String]`. sbt 2.x caches setting values and needs a JsonFormat for the
  // value type; untyped `Seq.empty` infers `Seq[Nothing]`, for which no JsonFormat exists (the fold's other call sites
  // infer `Seq[String]` from their non-empty branch, so only this both-empty call needs the annotation).
  Test / compile / scalacOptions --= versions.fold(scalaVersion.value)(
    for3 = Seq.empty[String],
    // test fixtures keep @nowarn that only Scala 3 needs (e.g. "unset private variable" of Java Bean fixtures)
    for2_13 = Seq("-Wunused:nowarn")
  ),
  coverageExcludedPackages := ".*DefCache.*" // DefCache is kind-a experimental utility
)

val dependencies = Seq(
  libraryDependencies ++= Seq(
    "org.scalameta" %% "munit" % versions.munit % Test
  ),
  libraryDependencies ++= versions.fold(scalaVersion.value)(
    for3 = Seq.empty,
    for2_13 = Seq(
      "org.scala-lang" % "scala-reflect" % scalaVersion.value % Provided,
      compilerPlugin(("org.typelevel" % "kind-projector" % versions.kindProjector).cross(CrossVersion.full))
    )
  )
)

val versionSchemeSettings = Seq(versionScheme := Some("early-semver"))

// Fails a RELEASE (non-snapshot version) of a published module that depends on a -SNAPSHOT artifact in any
// non-test configuration (library dependencies, transitive ones, compiler plugins). Snapshot publishing and
// publishLocal are unaffected, so we can keep testing (and publishing snapshots) against dependency snapshots.
// @transient: never cache it (sbt 2) - it has to run on every release.
@transient
val checkNoSnapshotDependencies =
  taskKey[Unit]("Fails when a release of a published module depends on a -SNAPSHOT artifact")

val publishSettings = Seq(
  checkNoSnapshotDependencies := {
    val project = thisProject.value.id
    if ((publish / skip).value || isSnapshot.value) ()
    else {
      val snapshots = update.value.configurations
        .map(report => report.configuration.name -> report)
        // skip test configurations, and the "-internal" ones mirroring compile/runtime/test
        .filterNot { case (name, _) => name.toLowerCase.contains("test") || name.endsWith("-internal") }
        .flatMap { case (name, report) => report.modules.map(module => module.module -> name) }
        // modules of this build always share its version, so only external dependencies matter
        .filter { case (module, _) => module.organization != organization.value }
        .filter { case (module, _) => module.revision.endsWith("-SNAPSHOT") }
        .groupBy { case (module, _) => s"${module.organization}:${module.name}:${module.revision}" }
        .map { case (module, configurations) =>
          s"$module (${configurations.map(_._2).distinct.sorted.mkString(", ")})"
        }
        .toList
        .sorted
      if (snapshots.nonEmpty) {
        val message = s"Refusing to release $project ${version.value} with SNAPSHOT dependencies:\n" +
          snapshots.map(dependency => s"  - $dependency").mkString("\n")
        throw new MessageOnlyException(message)
      }
    }
  },
  publish := publish.dependsOn(checkNoSnapshotDependencies).value,
  publishSigned := publishSigned.dependsOn(checkNoSnapshotDependencies).value,
  organization := "io.scalaland",
  homepage := Some(url("https://scalaland.io/chimney")),
  organizationHomepage := Some(url("https://scalaland.io")),
  licenses := Seq("Apache-2.0" -> url("https://www.apache.org/licenses/LICENSE-2.0")),
  scmInfo := Some(
    ScmInfo(url("https://github.com/scalalandio/chimney/"), "scm:git:git@github.com:scalalandio/chimney.git")
  ),
  startYear := Some(2017),
  developers := List(
    Developer("krzemin", "Piotr Krzemiński", "", url("https://github.com/krzemin")),
    Developer("MateuszKubuszok", "Mateusz Kubuszok", "", url("https://github.com/MateuszKubuszok"))
  ),
  pomExtra := (
    <issueManagement>
      <system>GitHub issues</system>
      <url>https://github.com/scalalandio/chimney/issues</url>
    </issueManagement>
  ),
  publishTo := {
    if (isSnapshot.value) Some(mavenCentralSnapshots)
    else localStaging.value
  },
  publishMavenStyle := true,
  Test / publishArtifact := false,
  pomIncludeRepository := { _ =>
    false
  },
  // Sonatype ignores isSnapshot setting and only looks at -SNAPSHOT suffix in version:
  //   https://central.sonatype.org/publish/publish-maven/#performing-a-snapshot-deployment
  // meanwhile sbt-git used to set up SNAPSHOT if there were uncommitted changes:
  //   https://github.com/sbt/sbt-git/issues/164
  // (now this suffix is empty by default) so we need to fix it manually.
  git.gitUncommittedChanges := git.gitCurrentTags.value.isEmpty,
  git.uncommittedSignifier := Some("SNAPSHOT")
)

val mimaSettings = Seq(
  mimaPreviousArtifacts := {
    val previousVersions = moduleName.value match {
      // The last released version. Bump it on every release.
      case "chimney" | "chimney-cats" | "chimney-protobufs" => Set("2.1.3")
      case _                                                => Set()
    }
    previousVersions.map(organization.value %% moduleName.value % _)
  },
  mimaFailOnNoPrevious := true
)

val noPublishSettings =
  Seq(publish / skip := true, publishArtifact := false)

// NOTE: sbt 2.x's in-core projectMatrix flipped the cell-id suffix scheme vs sbt 1.x (sbt-projectmatrix). Under
// sbt 1.x the Scala 2.13 cell was unsuffixed and Scala 3 was "3" (`chimney`, `chimney3`); under sbt 2.x the Scala 3
// cell is unsuffixed and Scala 2.13 is "2_13" (`chimney`, `chimney2_13`). Platform still lives in the name (JS/Native).
// These generated flat ids are the valid command-line references; the axis form `name@scalaBinaryVersion=3` also works
// for Scala 3 but not for 2.13 (the `.` in the value breaks the parser), so we stick to flat ids everywhere.
val ciCommand = (platform: String, scalaSuffix: String) => {
  val isJVM = platform == "JVM"
  val isSandwichable = isJVM
  // The `scalaSuffix` argument still uses the old sbt 1.x convention ("" = 2.13, "3" = Scala 3); translate it to the
  // sbt 2.x cell suffix ("" = Scala 3, "2_13" = Scala 2.13).
  val cellScalaSuffix = if (scalaSuffix == "3") "" else "2_13"

  val clean = Vector("clean")
  def withCoverage(tasks: String*): Vector[String] =
    "coverage" +: tasks.toVector :+ "coverageAggregate" :+ "coverageOff"

  val projects = for {
    name <- Vector(
      "chimney",
      "chimneyCats",
      "chimneyProtobufs",
      if (isJVM) "chimneyJavaCollections" else "",
      if (isJVM) "chimneyMacroSettingsTest" else "",
      if (isSandwichable) "chimneySandwichTests" else ""
    )
    if name.nonEmpty
  } yield s"$name${if (isJVM) "" else platform}$cellScalaSuffix"
  def tasksOf(name: String): Vector[String] = projects.map(project => s"$project/$name")

  val tasks = if (isJVM) {
    clean ++
      withCoverage((tasksOf("compile") ++ tasksOf("test") ++ tasksOf("coverageReport")).toSeq *) ++
      Vector("benchmarks2_13/compile") ++ // benchmarks is Scala 2.13 / JVM only
      tasksOf("mimaReportBinaryIssues")
  } else {
    clean ++ tasksOf("test")
  }

  tasks.mkString(" ; ")
}

val publishLocalForTests = {
  val jvm = for {
    module <- Vector("chimney", "chimneyCats", "chimneyProtobufs")
    cellScalaSuffix <- Vector("2_13", "") // Scala 2.13 then Scala 3
  } yield s"$module$cellScalaSuffix/publishLocal"
  val js = Vector("chimneyJS2_13/publishLocal") // Scala 2.13 / JS
  jvm ++ js
}.mkString(" ; ")

val releaseCommand = (tag: Seq[String]) => if (tag.nonEmpty) "publishSigned ; sonaRelease" else "publishSigned"

// modules

lazy val root = project
  .in(file("."))
  .enablePlugins(GitVersioning, GitBranchPrompt)
  .settings(settings)
  .settings(publishSettings)
  .settings(noPublishSettings)
  .aggregate(chimney.projectRefs *)
  .aggregate(chimneyEngineTestExtension.projectRefs *)
  .aggregate(chimneyChimneyExtensionTest.projectRefs *)
  .aggregate(chimneyCats.projectRefs *)
  .aggregate(chimneyJavaCollections.projectRefs *)
  .aggregate(chimneyMacroSettingsTest.projectRefs *)
  .aggregate(chimneyProtobufs.projectRefs *)
  .aggregate(chimneySandwichTests.projectRefs *)
  .settings(
    moduleName := "chimney-build",
    name := "chimney-build",
    description := "Build setup for Chimney modules",
    logo :=
      s"""Chimney ${(version).value} build for (${versions.scala213}, ${versions.scala3}) x (Scala JVM, Scala.js $scalaJSVersion, Scala Native $nativeVersion)
         |
         |This build uses sbt-projectmatrix with sbt-commandmatrix helper:
         | - Scala JVM adds no suffix to a project name seen in build.sbt
         | - Scala.js adds the "JS" suffix to a project name seen in build.sbt
         | - Scala Native adds the "Native" suffix to a project name seen in build.sbt
         | - Scala 3 adds no suffix to a project name seen in build.sbt
         | - Scala 2.13 adds the suffix "2_13" to a project name seen in build.sbt (sbt 2.x flipped the sbt 1.x scheme)
         |
         |When working with IntelliJ or Scala Metals, edit "ide.scala"/"ide.platform" in dev.properties (read by `dev` in project/BuildVersions.scala) to control which Scala version you're currently working with.
         |
         |If you need to test library locally in a different project, use publish-local-for-tests or manually publishLocal:
         | - chimney
         | - cats/protobufs integration (optional)
         |for the right Scala version and platform (see projects task).
         |""".stripMargin,
    usefulTasks := Seq(
      sbtwelcome.UsefulTask("projects", "List all projects generated by the build matrix").noAlias,
      sbtwelcome
        .UsefulTask(
          "test",
          "Compile and test all projects in all Scala versions and platforms (beware! it uses a lot of memory and might OOM!)"
        )
        .noAlias,
      sbtwelcome.UsefulTask("chimney/console", "Drop into REPL with Chimney DSL imported (3)").noAlias,
      sbtwelcome.UsefulTask("chimney2_13/console", "Drop into REPL with Chimney DSL imported (2.13)").noAlias,
      sbtwelcome
        .UsefulTask(releaseCommand(git.gitCurrentTags.value), "Publish everything to release or snapshot repository")
        .alias("ci-release"),
      sbtwelcome.UsefulTask("benchmarks/Jmh/run", "Run JMH benchmarks suite").alias("runBenchmarks"),
      sbtwelcome.UsefulTask(ciCommand("JVM", "3"), "CI pipeline for Scala 3 on JVM").alias("ci-jvm-3"),
      sbtwelcome.UsefulTask(ciCommand("JVM", ""), "CI pipeline for Scala 2.13 on JVM").alias("ci-jvm-2_13"),
      sbtwelcome.UsefulTask(ciCommand("JS", "3"), "CI pipeline for Scala 3 on Scala JS").alias("ci-js-3"),
      sbtwelcome.UsefulTask(ciCommand("JS", ""), "CI pipeline for Scala 2.13 on Scala JS").alias("ci-js-2_13"),
      sbtwelcome.UsefulTask(ciCommand("Native", "3"), "CI pipeline for Scala 3 on Scala Native").alias("ci-native-3"),
      sbtwelcome
        .UsefulTask(ciCommand("Native", ""), "CI pipeline for Scala 2.13 on Scala Native")
        .alias("ci-native-2_13"),
      sbtwelcome
        .UsefulTask(
          publishLocalForTests,
          "Publishes all Scala 2.13 and Scala 3 JVM artifacts to test snippets in documentation"
        )
        .alias("publish-local-for-tests")
    )
  )

lazy val chimney = projectMatrix
  .in(file("chimney"))
  .someVariations(versions.scalas, versions.platforms)(only1VersionInIDE *)
  .enablePlugins(GitVersioning, GitBranchPrompt)
  .disablePlugins(WelcomePlugin, ProtocPlugin)
  .settings(
    moduleName := "chimney",
    name := "chimney",
    description := "Scala library for boilerplate-free data rewriting"
  )
  .settings(settings *)
  .settings(versionSchemeSettings *)
  .settings(publishSettings *)
  .settings(mimaSettings *)
  .settings(dependencies *)
  .settings(
    Compile / console / initialCommands := "import io.scalaland.chimney.*, io.scalaland.chimney.dsl.*",
    Compile / doc / scalacOptions ++= versions.fold(scalaVersion.value)(
      for3 = Seq("-skip-by-regex:io\\.scalaland\\.chimney\\.internal"),
      for2_13 = Seq("-skip-packages", "io.scalaland.chimney.internal")
    ),
    libraryDependencies += "com.kubuszok" %% "hearth" % versions.hearth,
    // ChimneySpec is based on hearth-munit's MacroSuite (group/==>/compileErrors-check utilities).
    libraryDependencies += "com.kubuszok" %% "hearth-munit" % versions.hearth % Test,
    // Cross-quotes: on Scala 2 they are macros (part of hearth), on Scala 3 they are a compiler plugin.
    libraryDependencies ++= versions.fold(scalaVersion.value)(
      for2_13 = Seq.empty,
      for3 = Seq(compilerPlugin("com.kubuszok" %% "hearth-cross-quotes" % versions.hearth))
    ),
    // `@CrossMacroBundle` / `@CrossMacro` (the generated macro entry points) are macro annotations on Scala 2. Only
    // the main sources declare them, and with -Ymacro-annotations scalac resolves a local case class that shadows
    // another local case class of an enclosing block to the outer one, which some tests do.
    Compile / scalacOptions ++= versions
      .fold(scalaVersion.value)(for2_13 = Seq("-Ymacro-annotations"), for3 = Seq.empty),
    Test / scalacOptions -= "-Ymacro-annotations",
    // Changes to macros should not cause any runtime problems
    mimaBinaryIssueFilters := Seq(ProblemFilters.exclude[Problem]("io.scalaland.chimney.internal.compiletime.*"))
  )
  // Test-only Hearth StandardMacroExtension (ServiceLoader-registered) proving that third-party extensions are
  // consulted by the engine's built-in fallbacks. Must be a SEPARATE module: extension classes are loaded reflectively
  // at macro-expansion time, so they must be compiled before the test sources that trigger the expansion.
  // NOTE: this puts a test-scoped dependency on an unpublished artifact into the published pom - harmless for
  // consumers (test scope is not transitive), but TODO(hearth-extensions): consider pomPostProcess filtering.
  .dependsOn(chimneyEngineTestExtension % Test)

// Not published - see the comment at the `.dependsOn` in `chimney` above.
lazy val chimneyEngineTestExtension = projectMatrix
  .in(file("chimney-engine-test-extension"))
  .someVariations(versions.scalas, versions.platforms)(only1VersionInIDE *)
  .enablePlugins(GitVersioning, GitBranchPrompt)
  .disablePlugins(WelcomePlugin, ProtocPlugin)
  .settings(settings *)
  .settings(publishSettings *)
  .settings(noPublishSettings *)
  .settings(dependencies *)
  .settings(
    moduleName := "chimney-engine-test-extension",
    name := "chimney-engine-test-extension",
    description := "Test-only Hearth StandardMacroExtension used by chimney's engine test suites",
    mimaFailOnNoPrevious := false, // this module is not published
    libraryDependencies += "com.kubuszok" %% "hearth" % versions.hearth,
    // Cross-quotes: on Scala 2 they are macros (part of hearth), on Scala 3 they are a compiler plugin.
    libraryDependencies ++= versions.fold(scalaVersion.value)(
      for2_13 = Seq.empty,
      for3 = Seq(compilerPlugin("com.kubuszok" %% "hearth-cross-quotes" % versions.hearth))
    )
  )

// Test-only proof of Chimney's OWN engine-aware macro-extension SPI (io.scalaland.chimney.integrations.ChimneyMacroExtension).
// Unlike chimneyEngineTestExtension (which only implements Hearth's StdExtensions and so needs no chimney dep), this
// module IMPLEMENTS a Chimney SPI, so it needs chimney on the Compile classpath. It therefore CANNOT be depended upon by
// chimney (that would cycle); instead it depends on chimney and hosts its OWN specs (the chimney-protobufs pattern),
// which prove the ServiceLoader-registered handler is consulted from a SEPARATELY-COMPILED artifact.
lazy val chimneyChimneyExtensionTest = projectMatrix
  .in(file("chimney-chimney-extension-test"))
  .someVariations(versions.scalas, versions.platforms)(only1VersionInIDE *)
  .enablePlugins(GitVersioning, GitBranchPrompt)
  .disablePlugins(WelcomePlugin, ProtocPlugin)
  .settings(settings *)
  .settings(publishSettings *)
  .settings(noPublishSettings *)
  .settings(dependencies *)
  .settings(
    moduleName := "chimney-chimney-extension-test",
    name := "chimney-chimney-extension-test",
    description := "Test-only Chimney ChimneyMacroExtension used to prove the engine-aware macro-extension SPI",
    mimaFailOnNoPrevious := false, // this module is not published
    libraryDependencies += "com.kubuszok" %% "hearth" % versions.hearth,
    // Cross-quotes: on Scala 2 they are macros (part of hearth), on Scala 3 they are a compiler plugin.
    libraryDependencies ++= versions.fold(scalaVersion.value)(
      for2_13 = Seq.empty,
      for3 = Seq(compilerPlugin("com.kubuszok" %% "hearth-cross-quotes" % versions.hearth))
    )
  )
  .dependsOn(chimney % s"$Test->$Test;$Compile->$Compile")

lazy val chimneyCats = projectMatrix
  .in(file("chimney-cats"))
  .someVariations(versions.scalas, versions.platforms)(only1VersionInIDE *)
  .enablePlugins(GitVersioning, GitBranchPrompt)
  .disablePlugins(WelcomePlugin, ProtocPlugin)
  .settings(
    moduleName := "chimney-cats",
    name := "chimney-cats",
    description := "Integrations with selected Cats data types and type classes"
  )
  .settings(settings *)
  .settings(versionSchemeSettings *)
  .settings(publishSettings *)
  .settings(mimaSettings *)
  .settings(dependencies *)
  .settings(
    Compile / console / initialCommands := "import io.scalaland.chimney.*, io.scalaland.chimney.dsl.*, io.scalaland.chimney.cats.*",
    libraryDependencies += "org.typelevel" %% "cats-core" % versions.cats,
    libraryDependencies += "org.typelevel" %% "cats-laws" % versions.cats % Test,
    // Since 2.0.0 chimney-cats also ships a Chimney `ChimneyMacroExtension` (ServiceLoader-registered, see
    // src/main/resources/META-INF/services): engine-aware SpecialCaseHandlers restoring the total NonEmpty<->NonEmpty
    // (Traverse), NonEmptyMap/NonEmptySet and FunctionK conversions that used to live as `CatsDataImplicits`. The
    // handlers use Hearth's API + cross-quotes directly (hearth itself already comes transitively through chimney).
    libraryDependencies += "com.kubuszok" %% "hearth" % versions.hearth,
    // Cross-quotes: on Scala 2 they are macros (part of hearth), on Scala 3 they are a compiler plugin.
    libraryDependencies ++= versions.fold(scalaVersion.value)(
      for2_13 = Seq.empty,
      for3 = Seq(compilerPlugin("com.kubuszok" %% "hearth-cross-quotes" % versions.hearth))
    ),
    // Hearth StandardMacroExtension with IsCollection/IsMap providers for cats.data types (NonEmptyList, Chain, ...).
    // Test-scoped: it is consulted at MACRO-EXPANSION time of the TEST sources (ServiceLoader on the compile
    // classpath of the code being derived) - the specs prove cats collections derive WITHOUT chimney-cats implicits.
    // NOTE: kindlings' Scala 3 artifacts are built with Scala 3.8.4 (TASTy 28.8) - loading them requires chimney to
    // build with Scala 3.8+ (older compilers throw "Forward incompatible TASTy file" from hearth's extension loading).
    // Since hearth#325 (0.4.1) an unloadable extension jar is SKIPPED gracefully instead of poisoning every derivation
    // in the module - but the specs here obviously still need the extension to actually load.
    libraryDependencies += "com.kubuszok" %% "kindlings-cats-integration" % versions.kindlingsCatsIntegration % Test
  )
  .dependsOn(chimney % s"$Test->$Test;$Compile->$Compile")

// Since 2.0.0 this module is NOT published and contains NO implicits: Hearth's built-in std-extension providers
// (consulted by the engine's extension-fallback layer) support java.util collections, java.util.Optional and Java
// boxed primitives out of the box, without any import. The module remains as a test-only proof of that coverage
// (every type previously served by JavaCollectionsImplicits/JavaPrimitivesImplicits is still asserted here).
lazy val chimneyJavaCollections = projectMatrix
  .in(file("chimney-java-collections"))
  .someVariations(versions.scalas, List(VirtualAxis.jvm))(only1VersionInIDE *)
  .enablePlugins(GitVersioning, GitBranchPrompt)
  .disablePlugins(WelcomePlugin)
  .settings(
    moduleName := "chimney-java-collections",
    name := "chimney-java-collections",
    description := "Tests proving that java.util types are supported by Chimney out of the box (via Hearth std extensions)"
  )
  .settings(settings *)
  .settings(publishSettings *)
  .settings(noPublishSettings *)
  .settings(
    mimaFailOnNoPrevious := false // this module is not published
  )
  .dependsOn(chimney % s"$Test->$Test;$Compile->$Compile")

// Test-only module: -Xmacro-settings apply to the whole compilation, so the generated code's annotations and shape
// configured with them (chimney.nowarn, chimney.SuppressWarnings, chimney.partialFieldsPerMethod) can only be tested in a
// separate module. It is not used for the main
// test suite, since @nowarn could hide the warnings that it should catch in the generated code.
lazy val chimneyMacroSettingsTest = projectMatrix
  .in(file("chimney-macro-settings-test"))
  .someVariations(versions.scalas, List(VirtualAxis.jvm))(only1VersionInIDE *)
  .enablePlugins(GitVersioning, GitBranchPrompt)
  .disablePlugins(WelcomePlugin, ProtocPlugin)
  .settings(
    moduleName := "chimney-macro-settings-test",
    name := "chimney-macro-settings-test",
    description := "Tests of the generated code configured with -Xmacro-settings"
  )
  .settings(settings *)
  .settings(publishSettings *)
  .settings(noPublishSettings *)
  .settings(
    mimaFailOnNoPrevious := false, // this module is not published
    Test / scalacOptions ++= Seq(
      "-Xmacro-settings:chimney.nowarn=true",
      "-Xmacro-settings:chimney.SuppressWarnings=org.wartremover.warts.All;all",
      "-Xmacro-settings:chimney.partialFieldsPerMethod=7"
    )
  )
  .dependsOn(chimney % s"$Test->$Test;$Compile->$Compile")

lazy val chimneyProtobufs = projectMatrix
  .in(file("chimney-protobufs"))
  .someVariations(versions.scalas, versions.platforms)(
    (only1VersionInIDE :+ MatrixAction
      .ForPlatforms(VirtualAxis.js, VirtualAxis.native)
      .Settings(
        // Scala.js and Scala Native decided to not implement java.time and let an external library do it,
        // meanwhile we want to provide some type class instances for types in java.time.
        libraryDependencies += "io.github.cquiroz" %% "scala-java-time" % versions.scalaJavaTime
      )) *
  )
  .enablePlugins(GitVersioning, GitBranchPrompt)
  .disablePlugins(WelcomePlugin)
  .settings(
    moduleName := "chimney-protobufs",
    name := "chimney-protobufs",
    description := "Integrations with selected Protobufs build-in types"
  )
  .settings(settings *)
  .settings(versionSchemeSettings *)
  .settings(publishSettings *)
  .settings(mimaSettings *)
  .settings(
    Compile / console / initialCommands := "import io.scalaland.chimney.*, io.scalaland.chimney.dsl.*, io.scalaland.chimney.protobufs.*",
    scalacOptions := {
      // protobufs Compile mixes scalapb-generated classes with hand-written sources, and the strict scalacOptions
      // from settings:* break the generated code - keep the options minimal (compiler-plugin flags like -Xplugin/
      // -scalajs are injected by sbt AFTER this setting, so cross-quotes/Scala.js keep working); the hand-written
      // sources are therefore written in the -Xsource:3-free common syntax subset (see ProtobufsMacroExtension).
      if (scalacOptions.value.contains("-scalajs")) Seq("-scalajs") else Seq.empty
    },
    // Since 2.0.0 chimney-protobufs also ships a Hearth StandardMacroExtension (ServiceLoader-registered, see
    // src/main/resources/META-INF/services): std-extension providers for ByteString/wrappers.*Value/Timestamp
    // replaced the corresponding implicits, so those conversions work WITHOUT any import once this jar is on the
    // classpath. The providers use Hearth's API + cross-quotes directly, hence the explicit dependencies below
    // (hearth itself already comes transitively through the chimney module).
    libraryDependencies += "com.kubuszok" %% "hearth" % versions.hearth,
    // Cross-quotes: on Scala 2 they are macros (part of hearth), on Scala 3 they are a compiler plugin.
    libraryDependencies ++= versions.fold(scalaVersion.value)(
      for2_13 = Seq("org.scala-lang" % "scala-reflect" % scalaVersion.value % Provided),
      for3 = Seq(compilerPlugin("com.kubuszok" %% "hearth-cross-quotes" % versions.hearth))
    ),
    Compile / PB.targets := Seq(scalapb.gen() -> (Compile / sourceManaged).value / "scalapb"),
    Test / PB.protoSources += PB.externalSourcePath.value,
    Test / PB.targets := Seq(scalapb.gen() -> (Test / sourceManaged).value / "scalapb"),
    libraryDependencies += "com.thesamet.scalapb" %% "scalapb-runtime" % versions.scalapbRuntime % ProtobufConfig
  )
  .dependsOn(chimney % s"$Test->$Test;$Compile->$Compile")

lazy val chimneySandwichTestCases213 = projectMatrix
  .in(file("chimney-sandwich-test-cases-213"))
  .someVariations(List(versions.scala213), List(VirtualAxis.jvm))()
  .settings(settings *)
  .settings(publishSettings *)
  .settings(noPublishSettings *)
  .settings(
    moduleName := "chimney-sandwich-test-cases-213",
    name := "chimney-sandwich-test-cases-213",
    description := "Tests cases compiled with Scala 2.13 to test macros in 2.13x3 cross-compilation",
    mimaFailOnNoPrevious := false // this module is not published
  )

lazy val chimneySandwichTestCases3 = projectMatrix
  .in(file("chimney-sandwich-test-cases-3"))
  .someVariations(List(versions.scala3), List(VirtualAxis.jvm))()
  .settings(settings *)
  .settings(publishSettings *)
  .settings(noPublishSettings *)
  .settings(
    moduleName := "chimney-sandwich-test-cases-3",
    name := "chimney-sandwich-test-cases-3",
    description := "Tests cases compiled with Scala 3 to test macros in 2.13x3 cross-compilation",
    mimaFailOnNoPrevious := false, // this module is not published
    // PINNED to the newest Scala 3 line a Scala 2.13 subproject can still consume: since Scala 3.8 the
    // scala-library coordinate was unified and sbt REFUSES 2.13-depends-on-3.8+ sandwiches outright
    // ("[sbt-8728] Smorrebrod - the end of Scala 2.13-3.x sandwich", resolution asks for the nonexistent
    // org.scala-lang:scala-compiler:3.8.x) - and Scala 2.13's -Ytasty-reader cannot read TASTy 28.8 anyway.
    // This mirrors what real 2.13x3 sandwich users can do, so the fixture stays on 3.7.
    scalaVersion := versions.scala3Sandwich,
    // Unpublished fixture: don't force the JDK 17 bytecode floor - the Scala 2.13 CI job (temurin:11) compiles
    // this module for the 2.13x3 sandwich tests, and -release 17 cannot be honored by a compiler running on JDK 11.
    scalacOptions --= Seq("-release", "17")
  )

lazy val chimneySandwichTests = projectMatrix
  .in(file("chimney-sandwich-tests"))
  .someVariations(List(versions.scala213, versions.scala3), List(VirtualAxis.jvm))(only1VersionInIDE *)
  .settings(settings *)
  .settings(publishSettings *)
  .settings(noPublishSettings *)
  .settings(
    moduleName := "chimney-sandwich-tests",
    name := "chimney-sandwich-tests",
    description := "Tests macros in 2.13x3 cross-compilation",
    mimaFailOnNoPrevious := false, // this module is not published
    // This module IS the 2.13x3 sandwich: each cell depends on a test-cases fixture built with the OTHER Scala version
    // (Scala 3 cell -> chimney-sandwich-test-cases-213, Scala 2.13 cell -> chimney-sandwich-test-cases-3). sbt 2.x
    // rejects a cross-Scala projectDependency by default; opt in since the mismatch is the whole point here.
    allowMismatchScala := true
  )
  .dependsOn(chimney % s"$Test->$Test;$Compile->$Compile")
  .dependsOn(chimneySandwichTestCases213 % s"$Test->$Test;$Compile->$Compile")
  .dependsOn(chimneySandwichTestCases3 % s"$Test->$Test;$Compile->$Compile")

lazy val benchmarks = projectMatrix
  .in(file("benchmarks"))
  .someVariations(List(versions.scala213), List(VirtualAxis.jvm))(only1VersionInIDE *) // only makes sense for JVM
  .settings(
    moduleName := "chimney-benchmarks",
    name := "chimney-benchmarks",
    description := "Chimney benchmarking harness"
  )
  .enablePlugins(JmhPlugin)
  .disablePlugins(WelcomePlugin, ProtocPlugin)
  .settings(settings *)
  .settings(noPublishSettings *)
  .dependsOn(chimney)

//when having memory/GC-related errors during build, uncommenting this may be useful:
Global / concurrentRestrictions := Seq(
  Tags.limit(Tags.Compile, 2) // only 2 compilations at once
)
