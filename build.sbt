ThisBuild / organization := "net.wayfarerx"
ThisBuild / version := "1.2.0"
ThisBuild / scalaVersion := "3.10.1"

// Dependencies of the cross-built API are settings, because `%%%` picks the JVM or Scala.js build of each for the project
// that uses it.

lazy val catsVersion = "2.13.0"
lazy val CatsCore = Def.setting("org.typelevel" %%% "cats-core" % catsVersion)

lazy val circeVersion = "0.14.17"
lazy val CirceCore = Def.setting("io.circe" %%% "circe-core" % circeVersion)
lazy val CirceGeneric = "io.circe" %% "circe-generic" % circeVersion
lazy val CirceParser = "io.circe" %% "circe-parser" % circeVersion

lazy val nettyVersion = "4.2.22.Final"
lazy val NettyTransport = "io.netty" % "netty-transport" % nettyVersion

lazy val mockitoVersion = "5.25.0"
lazy val MockitoCore = "org.mockito" % "mockito-core" % mockitoVersion % Test

lazy val zioVersion = "2.1.27"
lazy val Zio = Def.setting("dev.zio" %%% "zio" % zioVersion)
lazy val ZioStreams = Def.setting("dev.zio" %%% "zio-streams" % zioVersion)
lazy val ZioConcurrent = "dev.zio" %% "zio-concurrent" % zioVersion
lazy val ZioTest = Def.setting("dev.zio" %%% "zio-test" % zioVersion % Test)
lazy val ZioTestSbt = Def.setting("dev.zio" %%% "zio-test-sbt" % zioVersion % Test)
lazy val ZioTestMagnolia = Def.setting("dev.zio" %%% "zio-test-magnolia" % zioVersion % Test)

lazy val zioHttpVersion = "3.12.0"
lazy val ZioHttp = "dev.zio" %% "zio-http" % zioHttpVersion

lazy val scalaFxVersion = "27.0.0-R39"
lazy val ScalaFx = ("org.scalafx" %% "scalafx" % scalaFxVersion)
  .exclude("org.openjfx", "javafx-fxml")
  .exclude("org.openjfx", "javafx-media")
  .exclude("org.openjfx", "javafx-swing")
  .exclude("org.openjfx", "javafx-web")

/**
 * The project that defines the API.
 */
lazy val api = crossProject(JSPlatform, JVMPlatform)
  .crossType(CrossType.Pure)
  .in(file("api"))
  .settings(
    name := "wiz-lights-api",
    libraryDependencies ++= Seq(
      CatsCore.value,
      CirceCore.value,
      Zio.value,
      ZioStreams.value,
      ZioTest.value,
      ZioTestSbt.value,
      ZioTestMagnolia.value
    ),
    testFrameworks += new TestFramework("zio.test.sbt.ZTestFramework")
  )

lazy val apiJVM = api.jvm
lazy val apiJS = api.js

/**
 * The project that defines the backend services.
 */
lazy val backend = (project in file("backend"))
  .settings(
    name := "wiz-lights-backend",
    libraryDependencies ++= Seq(
      CatsCore.value,
      CirceCore.value,
      CirceGeneric,
      CirceParser,
      NettyTransport,
      Zio.value,
      ZioStreams.value,
      ZioConcurrent,
      ZioTest.value,
      ZioTestSbt.value,
      ZioTestMagnolia.value,
      MockitoCore
    ),
    testFrameworks += new TestFramework("zio.test.sbt.ZTestFramework")
  ).dependsOn(apiJVM)

/**
 * The options the desktop application passes to the JVM, both when it is run by sbt and from its launcher.
 *
 * JavaFX loads native libraries, and Scala and Netty use `sun.misc.Unsafe`, both of which JDK 24+ warns about on
 * startup unless they are allowed.
 */
lazy val AppJavaOptions = Seq(
  "--enable-native-access=ALL-UNNAMED",
  "--sun-misc-unsafe-memory-access=allow"
)

/**
 * The project that defines the desktop application.
 *
 * `app/jpackageAppImage` builds the application under `app/target/jpackage/image`: `WiZ Lights.app` on macOS, or a
 * `WiZ Lights` directory with `WiZ Lights.exe` on Windows. `app/jpackageDmg` builds a disk image that holds it on macOS,
 * and `app/jpackageMsi` an installer for it on Windows, which needs the WiX Toolset on the `PATH`. Each runs on its own
 * operating system and targets the architecture of the JDK that runs sbt.
 *
 * The Windows launcher and installer are signed if `app / jpackageWinSignCommand` is set, for example in a `local.sbt`
 * that git ignores, to a command such as `Seq("signtool", "sign", "/fd", "SHA256", …)` that the file's path is
 * appended to.
 */
lazy val app = (project in file("app"))
  .enablePlugins(JPackagePlugin)
  .settings(
    name := "wiz-lights-app",
    fork := true,
    Compile / mainClass := Some("net.wayfarerx.wizlights.app.main.Main"),
    jpackageName := "WiZ Lights",
    jpackageIdentifier := "net.wayfarerx.wizlights",
    jpackageVendor := "wayfarerx.net",
    jpackageCopyright := "Copyright (c) 2026 wayfarerx.net",
    jpackageDescription := "Controls WiZ Connected lights on the local network.",
    jpackageIconName := "wiz-lights",
    // The upgrade code identifies the application to Windows Installer, so that each version replaces the last.
    // Never change it.
    jpackageWinUpgradeUuid := "a6e7b12b-0085-4053-88c5-f690d78eb0f4",
    run / javaOptions ++= AppJavaOptions,
    jpackageJavaOptions := AppJavaOptions,
    Compile / resourceGenerators += Def.task {
      val file = (Compile / resourceManaged).value / "net" / "wayfarerx" / "wizlights" / "app" / "about.properties"
      IO.writeLines(file, Seq(
        s"name=${jpackageName.value}",
        s"version=${version.value}",
        s"description=${jpackageDescription.value}",
        s"copyright=${jpackageCopyright.value}"
      ))
      Seq(file)
    }.taskValue,
    libraryDependencies ++= Seq(
      ScalaFx,
      Zio.value,
      ZioStreams.value,
      ZioTest.value,
      ZioTestSbt.value,
      ZioTestMagnolia.value
    ),
    testFrameworks += new TestFramework("zio.test.sbt.ZTestFramework")
  ).dependsOn(backend)

/**
 * The project that aggregates all the other projects.
 */
lazy val root = (project in file("."))
  .settings(
    name := "wiz-lights",
    publish / skip := true
  ).aggregate(apiJVM, apiJS, backend, app)


