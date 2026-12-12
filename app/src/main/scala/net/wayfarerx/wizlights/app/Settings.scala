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

import java.io.IOException
import java.nio.charset.StandardCharsets.UTF_8
import java.nio.file.StandardCopyOption.{ATOMIC_MOVE, REPLACE_EXISTING}
import java.nio.file.{Files, Path, Paths}
import java.util.Properties

import scala.jdk.CollectionConverters.*
import scala.util.Using

import zio.{IO, Queue, Ref, Scope, Task, UIO, URIO, ZIO}

/**
 * The settings the user has made in the application, kept in a properties file: the names the user has given to rooms,
 * groups and lights, stored under the keys `room-<room>`, `group-<room>-<group>` and `light-<MAC address>`, where each
 * light was last seen, stored as described by [[Placement]], and the user's virtual groups, stored as described by
 * [[VirtualGroup]].
 *
 * Settings are held in memory and written back to the file in the background whenever they change. Changes made while a
 * write is in progress are combined into the next one, and any change still pending when the scope closes is written
 * before it finishes. Each write replaces the whole file atomically, so it is never left half written.
 *
 * @param file    The properties file that holds the settings.
 * @param values  The current settings, by key.
 * @param pending Holds one element while there are changes that haven't been written yet.
 */
final class Settings private (file: Path, values: Ref[Map[String, String]], pending: Queue[Unit]):

  /** Returns every setting, by key. */
  def get: UIO[Map[String, String]] = values.get

  /**
   * Changes or removes a setting, and schedules a write if anything changed.
   *
   * @param key   The key of the setting.
   * @param value The new value of the setting, or none to remove it.
   */
  def set(key: String, value: Option[String]): UIO[Unit] =
    values
      .modify: current =>
        val next = value.fold(current - key)(current.updated(key, _))
        (next != current, next)
      .flatMap(changed => pending.offer(()).when(changed))
      .unit

  /** Writes the settings to the file each time they change, until interrupted. */
  private def saveAll: UIO[Nothing] =
    ZIO.uninterruptibleMask(restore => restore(pending.take) *> save).forever

  /** Writes the settings to the file if there are changes that haven't been written yet. */
  private def flush: UIO[Unit] =
    pending.poll.flatMap(ZIO.foreachDiscard(_)(_ => save))

  /** Writes the current settings to the file, logging any failure. */
  private def save: UIO[Unit] =
    values.get
      .flatMap(Settings.write(file, _))
      .catchAllCause(ZIO.logWarningCause(s"Unable to save settings to $file.", _))

/**
 * Factory for settings.
 */
object Settings:

  /**
   * The file that holds the settings by default: `WiZ Lights/settings.properties` in the user's application support
   * directory on macOS or in the user's roaming application data directory (`%APPDATA%`) on Windows, and
   * `.wx-wiz-lights.properties` in the user's home directory elsewhere.
   */
  def DefaultFile: Path =
    if OperatingSystem.isMacOS then
      OperatingSystem.home.resolve(Paths.get("Library", "Application Support", "WiZ Lights", "settings.properties"))
    else if OperatingSystem.isWindows then
      OperatingSystem.roamingAppData.resolve(Paths.get("WiZ Lights", "settings.properties"))
    else OperatingSystem.home.resolve(".wx-wiz-lights.properties")

  /** The comment written at the top of the file. */
  private val Comment =
    "WiZ Lights names (room-<room>, group-<room>-<group>, light-<MAC>), light locations (light-<MAC>-location) " +
      "and groups (virtual-<id>, virtual-<id>-members)."

  /**
   * Loads the settings from a file and keeps it up to date while the scope is open.
   *
   * A missing file holds no settings. A file that exists but can't be read, because of its permissions, its encoding
   * or a malformed escape, is logged and set aside, and the settings start empty, so the application always starts.
   *
   * @param file The properties file that holds the settings.
   * @return The settings loaded from the file, or empty settings if it doesn't exist or can't be read.
   */
  def make(file: Path = DefaultFile): URIO[Scope, Settings] =
    for
      loaded <- read(file).catchAll(setAside(file, _))
      values <- Ref.make(loaded)
      pending <- Queue.sliding[Unit](1)
      result = Settings(file, values, pending)
      _ <- ZIO.addFinalizer(result.flush)
      _ <- result.saveAll.forkScoped
    yield result

  /**
   * Moves a settings file that can't be read to `<name>.unreadable` on a blocking thread, replacing any older one, so
   * saving new settings doesn't overwrite it. The failure to read it is logged, along with where it was moved or why it
   * couldn't be.
   *
   * @param file  The properties file that couldn't be read.
   * @param error The reason it couldn't be read.
   * @return No settings.
   */
  private def setAside(file: Path, error: IOException): UIO[Map[String, String]] =
    val aside = file.resolveSibling(s"${file.getFileName}.unreadable")
    val reason = error.getMessage.stripSuffix(".")
    ZIO
      .attemptBlocking(Files.move(file, aside, REPLACE_EXISTING))
      .foldZIO(
        thrown =>
          ZIO.logWarning(s"$reason. Starting without settings, which may replace it: ${thrown.getMessage}"),
        _ => ZIO.logWarning(s"$reason. Starting without settings, and moved it to $aside.")
      )
      .as(Map.empty)

  /**
   * Reads settings from a properties file on a blocking thread.
   *
   * @param file The properties file to read.
   * @return The settings in the file, none if it doesn't exist, or an error that names the file if it can't be read.
   */
  private def read(file: Path): IO[IOException, Map[String, String]] =
    ZIO.attemptBlocking:
      if Files.notExists(file) then Map.empty
      else
        val properties = Properties()
        Using.resource(Files.newBufferedReader(file, UTF_8))(properties.load)
        properties.stringPropertyNames.asScala.iterator.map(key => key -> properties.getProperty(key)).toMap
    .mapError(thrown => IOException(s"Unable to read the settings in $file: ${thrown.getMessage}", thrown))

  /**
   * Replaces the contents of a properties file with settings on a blocking thread.
   *
   * The settings are written to a temporary file next to the target, which is then moved over it. If the file is a
   * symbolic link, the file it links to is replaced instead of the link. The directory that holds the file is created
   * if it doesn't exist.
   *
   * @param file   The properties file to write.
   * @param values The settings to write, by key.
   */
  private def write(file: Path, values: Map[String, String]): Task[Unit] =
    ZIO.attemptBlocking:
      val target = if Files.isSymbolicLink(file) then file.toRealPath() else file
      Option(target.getParent).foreach(Files.createDirectories(_))
      val temporary = target.resolveSibling(s"${target.getFileName}.tmp")
      val properties = Properties()
      values.foreach((key, value) => properties.setProperty(key, value))
      Using.resource(Files.newBufferedWriter(temporary, UTF_8))(properties.store(_, Comment))
      Files.move(temporary, target, REPLACE_EXISTING, ATOMIC_MOVE)
    .unit
