/*
 * Copyright (c) 2026 wayfarerx.net.
 *
 * This file is licensed to You under the Apache License, Version 2.0
 * (the "License"); you may not use this file except in compliance with
 * the License.  You may obtain a copy of the License at
 *
 *    http://www.apache.org/licenses/LICENSE-2.0
 *
 * Unless required by applicable law or agreed to in writing, software
 * distributed under the License is distributed on an "AS IS" BASIS,
 * WITHOUT WARRANTIES OR CONDITIONS OF ANY KIND, either express or implied.
 * See the License for the specific language governing permissions and
 * limitations under the License.
 */

import scala.sys.process.{Process, ProcessLogger}

import sbt.*
import sbt.Keys.*

/**
 * Packages a project as a macOS or Windows application with the JDK's jpackage tool.
 *
 * The project's runtime classpath is staged as jars, jdeps works out which JDK modules they need, and jpackage builds
 * an application image with a runtime trimmed to those modules, then optionally a disk image (macOS) or an MSI
 * installer (Windows) from it. jpackage only packages for the operating system it runs on, so each package must be
 * built there. The JDK tools are taken from the project's `javaHome`, or from the JDK running sbt if it isn't set. The
 * JavaFX jars on the classpath are specific to the operating system and architecture of the JDK that resolved them, so
 * the application runs on those.
 */
object JPackagePlugin extends AutoPlugin {

  object autoImport {

    val jpackageName = settingKey[String]("The name of the application.")
    val jpackageIdentifier = settingKey[String]("The macOS bundle identifier of the application.")
    val jpackageVendor = settingKey[String]("The vendor of the application.")
    val jpackageCopyright = settingKey[String]("The copyright notice of the application.")
    val jpackageDescription = settingKey[String]("A short description of the application.")
    val jpackageAppVersion = settingKey[String]("The version of the application, derived from `version`.")
    val jpackageResources = settingKey[File]("The directory of resources that override jpackage's defaults.")
    val jpackageIconName = settingKey[String]("The name of the icon in jpackageResources, without .icns or .ico.")
    val jpackageIcon = settingKey[File]("The application's icon: .icns on macOS and .ico on Windows.")
    val jpackageJavaOptions = settingKey[Seq[String]]("The options passed to the JVM by the application launcher.")
    val jpackageExtraModules = settingKey[Seq[String]]("JDK modules to include beyond the ones jdeps finds.")
    val jpackageJlinkOptions = settingKey[Seq[String]]("The options jpackage passes to jlink.")
    val jpackageWinUpgradeUuid = settingKey[String]("The Windows upgrade code, which must stay the same across versions.")
    val jpackageWinPerUserInstall = settingKey[Boolean]("Installs for the current user only, without administrator rights.")
    val jpackageWinSignCommand = settingKey[Seq[String]](
      "The command that signs a file on Windows, which the file's path is appended to, or none to leave files unsigned."
    )
    val jpackageTarget = settingKey[File]("The directory jpackage works in.")
    val jpackageInput = taskKey[File]("Stages the runtime classpath as jars in a directory.")
    val jpackageModules = taskKey[Seq[String]]("The JDK modules the application needs.")
    val jpackageAppImage = taskKey[File]("Builds the application: a macOS bundle or a Windows application directory.")
    val jpackageDmg = taskKey[File]("Builds a macOS disk image that holds the application bundle.")
    val jpackageMsi = taskKey[File]("Builds a Windows installer for the application directory.")
  }

  import autoImport.*

  override def requires: Plugins = plugins.JvmPlugin

  override def projectSettings: Seq[Setting[?]] = Seq(
    jpackageName := name.value,
    jpackageVendor := organization.value,
    jpackageCopyright := "",
    jpackageDescription := name.value,
    jpackageAppVersion := appVersion(version.value),
    jpackageResources := sourceDirectory.value / "package" / (if (isWindows) "windows" else "macos"),
    jpackageIconName := name.value,
    jpackageIcon := jpackageResources.value / s"${jpackageIconName.value}.${if (isWindows) "ico" else "icns"}",
    jpackageJavaOptions := Seq.empty,
    jpackageExtraModules := Seq.empty,
    jpackageJlinkOptions := Seq("--strip-debug", "--no-header-files", "--no-man-pages", "--strip-native-commands"),
    jpackageWinPerUserInstall := true,
    jpackageWinSignCommand := Seq.empty,
    jpackageTarget := target.value / "jpackage",
    jpackageInput := {
      val directory = jpackageTarget.value / "input"
      IO.delete(directory)
      val jars = (Runtime / fullClasspathAsJars).value.map(_.data).filter(_.isFile)
      IO.copy(jars.map(jar => jar -> directory / jar.getName), CopyOptions().withOverwrite(true))
      directory
    },
    jpackageModules := {
      val log = streams.value.log
      val home = jdk(javaHome.value)
      val input = jpackageInput.value
      val jars = (input * "*.jar").get.map(_.getAbsolutePath).sorted
      val command = Seq(
        tool(home, "jdeps"),
        "--print-module-deps",
        "--ignore-missing-deps",
        "--multi-release",
        release(home)
      ) ++ jars
      val output = new StringBuilder
      val exit = Process(command).!(ProcessLogger(line => output.append(line).append('\n'), line => log.debug(line)))
      if (exit != 0) sys.error(s"jdeps failed with exit code $exit:\n$output")
      // The modules are on the last line, after any warnings about split packages.
      val found = output.toString.linesIterator
        .map(_.trim)
        .filter(line => line.nonEmpty && !line.startsWith("Warning:"))
        .toSeq
        .lastOption
        .getOrElse(sys.error("jdeps printed no modules."))
        .split(',').map(_.trim).filter(_.nonEmpty).toSeq
      val modules = (found ++ jpackageExtraModules.value).distinct.sorted
      log.info(s"Application modules: ${modules.mkString(", ")}")
      modules
    },
    jpackageAppImage := {
      requireSupported()
      val log = streams.value.log
      val home = jdk(javaHome.value)
      val input = jpackageInput.value
      val mainJar = (Compile / packageBin).value.getName
      val main = (Compile / mainClass).value.getOrElse(sys.error("Set `Compile / mainClass` to package the app."))
      val modules = jpackageModules.value
      val destination = jpackageTarget.value / "image"
      val application = destination / (if (isWindows) jpackageName.value else s"${jpackageName.value}.app")
      val platformOptions =
        if (isWindows) Seq.empty
        else Seq(
          "--mac-package-identifier", jpackageIdentifier.value,
          "--mac-package-name", jpackageName.value
        )
      IO.delete(destination)
      exec(
        log,
        Seq(
          tool(home, "jpackage"),
          "--type", "app-image",
          "--name", jpackageName.value,
          "--app-version", jpackageAppVersion.value,
          "--vendor", jpackageVendor.value,
          "--copyright", jpackageCopyright.value,
          "--description", jpackageDescription.value,
          "--input", input.getAbsolutePath,
          "--main-jar", mainJar,
          "--main-class", main,
          "--icon", jpackageIcon.value.getAbsolutePath,
          "--resource-dir", jpackageResources.value.getAbsolutePath,
          "--add-modules", modules.mkString(","),
          "--jlink-options", jpackageJlinkOptions.value.mkString(" "),
          "--dest", destination.getAbsolutePath
        ) ++ platformOptions ++ jpackageJavaOptions.value.flatMap(option => Seq("--java-options", option))
      )
      if (isWindows) sign(log, jpackageWinSignCommand.value, application / s"${jpackageName.value}.exe")
      log.info(s"Built $application")
      application
    },
    jpackageDmg := {
      requireMacOS()
      val log = streams.value.log
      val home = jdk(javaHome.value)
      val application = jpackageAppImage.value
      val destination = jpackageTarget.value / "dmg"
      IO.delete(destination)
      exec(
        log,
        Seq(
          tool(home, "jpackage"),
          "--type", "dmg",
          "--name", jpackageName.value,
          "--app-version", jpackageAppVersion.value,
          "--vendor", jpackageVendor.value,
          "--copyright", jpackageCopyright.value,
          "--description", jpackageDescription.value,
          "--app-image", application.getAbsolutePath,
          "--resource-dir", jpackageResources.value.getAbsolutePath,
          "--dest", destination.getAbsolutePath
        )
      )
      val dmg = (destination * "*.dmg").get.headOption
        .getOrElse(sys.error(s"jpackage made no disk image in $destination"))
      log.info(s"Built $dmg")
      dmg
    },
    jpackageMsi := {
      requireWindows()
      val log = streams.value.log
      val home = jdk(javaHome.value)
      val application = jpackageAppImage.value
      val destination = jpackageTarget.value / "msi"
      IO.delete(destination)
      exec(
        log,
        Seq(
          tool(home, "jpackage"),
          "--type", "msi",
          "--name", jpackageName.value,
          "--app-version", jpackageAppVersion.value,
          "--vendor", jpackageVendor.value,
          "--copyright", jpackageCopyright.value,
          "--description", jpackageDescription.value,
          "--app-image", application.getAbsolutePath,
          "--resource-dir", jpackageResources.value.getAbsolutePath,
          "--win-upgrade-uuid", jpackageWinUpgradeUuid.value,
          "--win-menu",
          "--win-menu-group", jpackageName.value,
          "--win-shortcut",
          "--win-dir-chooser",
          "--dest", destination.getAbsolutePath
        ) ++ (if (jpackageWinPerUserInstall.value) Seq("--win-per-user-install") else Seq.empty)
      )
      val msi = (destination * "*.msi").get.headOption
        .getOrElse(sys.error(s"jpackage made no installer in $destination"))
      sign(log, jpackageWinSignCommand.value, msi)
      log.info(s"Built $msi")
      msi
    }
  )

  /** True if sbt is running on macOS. */
  private def isMacOS: Boolean = sys.props("os.name").startsWith("Mac")

  /** True if sbt is running on Windows. */
  private def isWindows: Boolean = sys.props("os.name").startsWith("Windows")

  /**
   * Derives a version jpackage accepts on macOS and Windows from a build version: its leading numbers, without any
   * qualifier such as `-SNAPSHOT`. macOS requires one to three numbers, the first of which is at least one, and Windows
   * allows at most 255 for the first two and 65535 for the third.
   */
  private def appVersion(version: String): String = {
    val numbers = version.takeWhile(c => c.isDigit || c == '.').split('.').filter(_.nonEmpty)
    val limits = Seq(255, 255, 65535)
    if (
      numbers.isEmpty || numbers.length > 3 || numbers.head.toInt < 1 ||
        numbers.zip(limits).exists { case (number, limit) => number.toInt > limit }
    ) sys.error(
      s"Version $version can't be packaged, which needs 1 to 3 numbers, the first at least 1, " +
        "the first two at most 255 and the third at most 65535."
    )
    numbers.mkString(".")
  }

  /** The JDK to take the tools from: the project's `javaHome`, or the JDK running sbt. */
  private def jdk(javaHome: Option[File]): File = javaHome.getOrElse(file(sys.props("java.home")))

  /** The path of a tool in a JDK, which must exist. */
  private def tool(home: File, name: String): String = {
    val path = home / "bin" / (if (isWindows) s"$name.exe" else name)
    if (!path.isFile) sys.error(s"$path doesn't exist; set `javaHome` to a full JDK.")
    path.getAbsolutePath
  }

  /** The feature release of a JDK, such as `25`, read from its `release` file. */
  private def release(home: File): String = {
    val Version = """JAVA_VERSION="(\d+).*""".r
    IO.readLines(home / "release").collectFirst { case Version(feature) => feature }
      .getOrElse(sys.error(s"Unable to find the version of the JDK in $home."))
  }

  /** Fails unless sbt is running on macOS or Windows. */
  private def requireSupported(): Unit =
    if (!isMacOS && !isWindows) sys.error("The application can only be packaged on macOS or Windows.")

  /** Fails unless sbt is running on macOS. */
  private def requireMacOS(): Unit =
    if (!isMacOS) sys.error("A disk image can only be built on macOS.")

  /** Fails unless sbt is running on Windows. */
  private def requireWindows(): Unit =
    if (!isWindows) sys.error("An MSI installer can only be built on Windows.")

  /**
   * Signs a file with a command, if there is one, or logs that it is left unsigned.
   *
   * @param log     The log to write to.
   * @param command The command that signs a file, which the file's path is appended to, or none.
   * @param file    The file to sign.
   */
  private def sign(log: Logger, command: Seq[String], file: File): Unit =
    if (command.isEmpty) log.info(s"Not signing $file because jpackageWinSignCommand is empty.")
    else exec(log, command :+ file.getAbsolutePath)

  /** Runs a command, logging its output, and fails if it does. */
  private def exec(log: Logger, command: Seq[String]): Unit = {
    log.debug(command.mkString(" "))
    val exit = Process(command).!(ProcessLogger(line => log.info(line), line => log.warn(line)))
    if (exit != 0) sys.error(s"${command.head} failed with exit code $exit.")
  }
}
