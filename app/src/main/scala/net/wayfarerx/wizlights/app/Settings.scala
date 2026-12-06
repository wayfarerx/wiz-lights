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

import zio.{IO, Queue, Ref, Scope, Task, UIO, ZIO}

/**
 * The settings the user has made in the application, kept in a properties file. For now, these are the names the user
 * has given to rooms, groups and lights, stored under the keys `room-<room>`, `group-<room>-<group>` and
 * `light-<MAC address>`.
 *
 * Settings are held in memory and written back to the file in the background whenever they change. Changes made while a
 * write is in progress are combined into the next one, and any change still pending when the scope closes is written
 * before it finishes. Each write replaces the whole file atomically, so it is never left half written.
 *
 * @param file    The properties file that holds the settings.
 * @param names   The current names, by key.
 * @param pending Holds one element while there are changes that haven't been written yet.
 */
final class Settings private (file: Path, names: Ref[Map[String, String]], pending: Queue[Unit]):

  /** Returns every name, by key. */
  def get: UIO[Map[String, String]] = names.get

  /**
   * Gives an item a name, or removes its name, and schedules a write if anything changed.
   *
   * @param key  The key of the item to name.
   * @param name The new name of the item, or none to remove its name.
   */
  def rename(key: String, name: Option[String]): UIO[Unit] =
    names
      .modify: current =>
        val next = name.fold(current - key)(current.updated(key, _))
        (next != current, next)
      .flatMap(changed => pending.offer(()).when(changed))
      .unit

  /** Writes the names to the file each time they change, until interrupted. */
  private def saveAll: UIO[Nothing] =
    ZIO.uninterruptibleMask(restore => restore(pending.take) *> save).forever

  /** Writes the names to the file if there are changes that haven't been written yet. */
  private def flush: UIO[Unit] =
    pending.poll.flatMap(ZIO.foreachDiscard(_)(_ => save))

  /** Writes the current names to the file, logging any failure. */
  private def save: UIO[Unit] =
    names.get
      .flatMap(Settings.write(file, _))
      .catchAllCause(ZIO.logWarningCause(s"Unable to save names to $file.", _))

/**
 * Factory for settings.
 */
object Settings:

  /** The file that holds the settings by default: `.wx-wiz-lights.properties` in the user's home directory. */
  def DefaultFile: Path = Paths.get(java.lang.System.getProperty("user.home"), ".wx-wiz-lights.properties")

  /** The comment written at the top of the file. */
  private val Comment = "WiZ Lights names: room-<room>, group-<room>-<group> and light-<MAC address>."

  /**
   * Loads the settings from a file and keeps it up to date while the scope is open.
   *
   * A missing file holds no settings. A file that exists but can't be read, because of its permissions, its encoding
   * or a malformed escape, fails instead, so the application refuses to start rather than overwrite it.
   *
   * @param file The properties file that holds the settings.
   * @return The settings loaded from the file, or an error that names the file if it can't be read.
   */
  def make(file: Path = DefaultFile): ZIO[Scope, IOException, Settings] =
    for
      loaded <- read(file)
      names <- Ref.make(loaded)
      pending <- Queue.sliding[Unit](1)
      result = Settings(file, names, pending)
      _ <- ZIO.addFinalizer(result.flush)
      _ <- result.saveAll.forkScoped
    yield result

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
   * Replaces the contents of a properties file with names on a blocking thread.
   *
   * The names are written to a temporary file next to the target, which is then moved over it. If the file is a
   * symbolic link, the file it links to is replaced instead of the link.
   *
   * @param file  The properties file to write.
   * @param names The names to write, by key.
   */
  private def write(file: Path, names: Map[String, String]): Task[Unit] =
    ZIO.attemptBlocking:
      val target = if Files.isSymbolicLink(file) then file.toRealPath() else file
      val temporary = target.resolveSibling(s"${target.getFileName}.tmp")
      val properties = Properties()
      names.foreach((key, name) => properties.setProperty(key, name))
      Using.resource(Files.newBufferedWriter(temporary, UTF_8))(properties.store(_, Comment))
      Files.move(temporary, target, REPLACE_EXISTING, ATOMIC_MOVE)
    .unit
