import org.scalajs.linker.interface.ModuleKind

// The library is compiled with the Scala 3.9 LTS: every user on 3.9 or newer can consume it.
val scala3Lts = "3.9.0"
// Newest Scala 3, used in CI to check that the macros still expand correctly on current compilers.
val scala3Next = "3.10.1"

val sqliteJdbcVersion = "3.54.1.0"
// The SQLite amalgamation (sqlite3.c) compiled into Scala Native binaries.
val sqliteAmalgamationVersion = "3.54.0"
val munitVersion = "1.3.6"
// java.time for Scala.js and Scala Native.
val scalaJavaTimeVersion = "2.6.0"

ThisBuild / organization := "com.github.lolgab"
ThisBuild / homepage := Some(uri("https://github.com/lolgab/sqlitescala"))
ThisBuild / licenses := List(License.Apache2)
ThisBuild / developers := List(
  Developer("lolgab", "Lorenzo Gabriele", "", uri("https://github.com/lolgab"))
)
ThisBuild / scmInfo := Some(
  ScmInfo(uri("https://github.com/lolgab/sqlitescala"), "scm:git:git@github.com:lolgab/sqlitescala.git")
)
ThisBuild / scalaVersion := scala3Lts
ThisBuild / crossScalaVersions := Seq(scala3Lts, scala3Next)
ThisBuild / versionScheme := Some("early-semver")

val commonSettings = Seq(
  scalacOptions ++= Seq(
    "-deprecation",
    "-feature",
    "-unchecked",
    "-Wunused:all",
    "-Werror"
  ),
  Test / scalacOptions += "-Xcheck-macros",
  // Binary compatibility checks start automatically after the first stable release tag.
  mimaPreviousArtifacts :=
    previousStableVersion.value
      .map(v => organization.value %% moduleName.value % v)
      .toSet,
  libraryDependencies += "org.scalameta" %% "munit" % munitVersion % Test
)

// Scala.js and Scala Native artifacts: no MiMa (it reads JVM bytecode), java.time polyfill.
val nonJvmSettings = Seq(
  mimaPreviousArtifacts := Set.empty,
  libraryDependencies += "io.github.cquiroz" %% "scala-java-time" % scalaJavaTimeVersion
)

val jsSettings = nonJvmSettings ++ Seq(
  // Tests load node:sqlite and sql.js with require().
  Test / scalaJSLinkerConfig ~= (_.withModuleKind(ModuleKind.CommonJSModule))
)

// Math functions (sqrt, pow, ln, mod, ...) are part of the SQL that sqlitescala generates. The JVM driver and
// Node.js enable them; the amalgamation needs the flag.
val nativeSettings = nonJvmSettings ++ Seq(
  nativeConfig ~= (_.withCompileOptions(_ :+ "-DSQLITE_ENABLE_MATH_FUNCTIONS"))
)

val jvmNativeSources =
  Compile / unmanagedSourceDirectories += baseDirectory.value.getParentFile / "jvm-native" / "src" / "main" / "scala"

// The repository directory, for the tests that read committed files (all platforms).
val buildInfo = Test / sourceGenerators += Def.task {
  val file = (Test / sourceManaged).value / "sqlitescala" / "tests" / "BuildInfo.scala"
  val base = (ThisBuild / baseDirectory).value.getAbsolutePath.replace("\\", "/")
  IO.write(
    file,
    s"""package sqlitescala.tests
       |
       |object BuildInfo:
       |  val baseDirectory: String = "$base"
       |""".stripMargin
  )
  Seq(file)
}.taskValue

val noPublish = Seq(publish / skip := true, mimaPreviousArtifacts := Set.empty)

lazy val root = project
  .in(file("."))
  .aggregate(jvm, js, native)
  .settings(name := "sqlitescala-root")
  .settings(noPublish)

// Per-platform aggregates, used by CI: `sbt jvm/testFull`, `sbt js/testFull`, `sbt native/testFull`.
lazy val jvm = project
  .in(file("modules/.aggregates/jvm"))
  .aggregate(core.jvm, driver.jvm, tests.jvm)
  .settings(noPublish)

lazy val js = project
  .in(file("modules/.aggregates/js"))
  .aggregate(core.js, driver.js, sqljs, tests.js, sqljsTests)
  .settings(noPublish)

lazy val native = project
  .in(file("modules/.aggregates/native"))
  .aggregate(core.native, driver.native, tests.native)
  .settings(noPublish)

lazy val core = crossProject(JVMPlatform, JSPlatform, NativePlatform)
  .crossType(CrossType.Pure)
  .in(file("modules/core"))
  .settings(commonSettings)
  .settings(
    name := "sqlitescala-core",
    description :=
      "Write SQLite queries, triggers and SQL functions in plain Scala; macros compile them to SQL."
  )
  .jsSettings(jsSettings)
  .nativeSettings(nativeSettings)

// One driver per platform, with the same API: sqlite-jdbc on the JVM, the SQLite C API on Scala Native,
// node:sqlite on Node.js.
lazy val driver = crossProject(JVMPlatform, JSPlatform, NativePlatform)
  .crossType(CrossType.Full)
  .in(file("modules/driver"))
  .dependsOn(core)
  .settings(commonSettings)
  .settings(
    name := "sqlitescala-driver",
    description := "Open SQLite databases and run sqlitescala statements on the JVM, Scala Native and Node.js."
  )
  .jvmSettings(libraryDependencies += "org.xerial" % "sqlite-jdbc" % sqliteJdbcVersion)
  // The table generator command line (file access): JVM and Scala Native.
  .jvmSettings(jvmNativeSources)
  .nativeSettings(jvmNativeSources)
  .jsSettings(jsSettings)
  .nativeSettings(nativeSettings)
  .nativeSettings(
    libraryDependencies += "com.github.lolgab" % "scala-native-sqlite-amalgamation" % sqliteAmalgamationVersion
  )

// SQLite in the browser (and Node.js) through sql.js (WebAssembly).
lazy val sqljs = project
  .in(file("modules/sqljs"))
  .enablePlugins(ScalaJSPlugin)
  .dependsOn(core.js)
  .settings(commonSettings)
  .settings(jsSettings)
  .settings(
    name := "sqlitescala-sqljs",
    description := "Run sqlitescala statements on sql.js, SQLite compiled to WebAssembly, in the browser."
  )

// The test suites, shared by every platform. Not published.
lazy val tests = crossProject(JVMPlatform, JSPlatform, NativePlatform)
  .crossType(CrossType.Full)
  .in(file("modules/tests"))
  .dependsOn(core, driver)
  .settings(commonSettings)
  .settings(noPublish)
  .settings(name := "sqlitescala-tests", buildInfo)
  .jvmSettings(Test / fork := true)
  .jsSettings(jsSettings)
  .nativeSettings(nativeSettings)

// The shared suites again, on sql.js. Not published.
lazy val sqljsTests = project
  .in(file("modules/sqljs-tests"))
  .enablePlugins(ScalaJSPlugin)
  .dependsOn(core.js, sqljs)
  .settings(commonSettings)
  .settings(jsSettings)
  .settings(noPublish)
  .settings(
    name := "sqlitescala-sqljs-tests",
    buildInfo,
    Test / unmanagedSourceDirectories += (ThisBuild / baseDirectory).value / "modules/tests/shared/src/test/scala"
  )
