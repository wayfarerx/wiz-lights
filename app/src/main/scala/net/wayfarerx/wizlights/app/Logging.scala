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

package net.wayfarerx.wizlights
package app

import java.io.{IOException, PrintStream}
import java.nio.charset.StandardCharsets.UTF_8
import java.nio.file.StandardCopyOption.REPLACE_EXISTING
import java.nio.file.{Files, Path, Paths}

import zio.{IO, LogLevel, Runtime, Scope, UIO, URIO, ZIO, ZLayer, ZLogger}

/**
 * Sends the application's output to a log file when it runs as a packaged macOS or Windows application, where its
 * standard output and error go nowhere.
 *
 * While the log file is open, it replaces ZIO's console logger and receives everything written to `System.out` and
 * `System.err`, such as JavaFX warnings and uncaught exceptions. The previous run's log is kept next to it.
 */
object Logging:

  /**
   * The file to log to by default when the application was packaged by jpackage: `WiZ Lights/wiz-lights.log` in the
   * user's logs directory on macOS, or `WiZ Lights\Logs\wiz-lights.log` in the user's local application data directory
   * (`%LOCALAPPDATA%`) on Windows. There is none otherwise.
   */
  def DefaultFile: Option[Path] =
    if !isPackaged then None
    else if OperatingSystem.isMacOS then
      Some(OperatingSystem.home.resolve(Paths.get("Library", "Logs", "WiZ Lights", "wiz-lights.log")))
    else if OperatingSystem.isWindows then
      Some(OperatingSystem.localAppData.resolve(Paths.get("WiZ Lights", "Logs", "wiz-lights.log")))
    else None

  /**
   * A layer that logs to a file while it is in use, for use as the application's bootstrap.
   *
   * If the file can't be opened, a warning is logged to the console and the application logs there instead.
   *
   * @param file The file to log to, or none to log to the console.
   * @return A layer that logs to the file while it is in use.
   */
  def layer(file: Option[Path] = DefaultFile): ZLayer[Any, Nothing, Unit] =
    ZLayer.scoped(ZIO.foreachDiscard(file)(redirect))

  /** True if the application was launched by a jpackage launcher, which sets this property. */
  private def isPackaged: Boolean = java.lang.System.getProperty("jpackage.app-path") != null

  /**
   * Sends ZIO's log and the standard streams to a file until the scope closes.
   *
   * @param file The file to log to.
   */
  private def redirect(file: Path): URIO[Scope, Unit] =
    ZIO.acquireRelease(open(file))(restore).foldZIO(
      thrown => ZIO.logWarning(s"Unable to log to $file: ${thrown.getMessage}"),
      redirected =>
        Runtime.removeDefaultLoggers.build *> ZIO.withLoggerScoped(
          ZLogger.default.map(redirected.stream.println).filterLogLevel(_ >= LogLevel.Info)
        )
    )

  /**
   * Opens a log file on a blocking thread and sends the standard streams to it.
   *
   * The directory that holds the file is created if it doesn't exist, and a previous log is renamed to
   * `<name>.old.log`, replacing any older one.
   *
   * @param file The file to log to.
   * @return The open log file and the standard streams it replaced.
   */
  private def open(file: Path): IO[IOException, Redirected] =
    ZIO.attemptBlockingIO:
      Option(file.getParent).foreach(Files.createDirectories(_))
      if Files.exists(file) then
        val name = file.getFileName.toString
        Files.move(file, file.resolveSibling(s"${name.stripSuffix(".log")}.old.log"), REPLACE_EXISTING)
      val stream = PrintStream(Files.newOutputStream(file), true, UTF_8)
      val redirected = Redirected(stream, java.lang.System.out, java.lang.System.err)
      java.lang.System.setOut(stream)
      java.lang.System.setErr(stream)
      redirected

  /**
   * Restores the standard streams and closes the log file.
   *
   * @param redirected The open log file and the standard streams it replaced.
   */
  private def restore(redirected: Redirected): UIO[Unit] =
    ZIO.succeed:
      java.lang.System.setOut(redirected.out)
      java.lang.System.setErr(redirected.err)
      redirected.stream.close()

  /**
   * An open log file and the standard streams it replaced.
   *
   * @param stream The stream that writes to the log file.
   * @param out    The standard output stream it replaced.
   * @param err    The standard error stream it replaced.
   */
  private case class Redirected(stream: PrintStream, out: PrintStream, err: PrintStream)
