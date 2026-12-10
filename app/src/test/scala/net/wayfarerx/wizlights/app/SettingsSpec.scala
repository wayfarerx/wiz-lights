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

import java.nio.charset.StandardCharsets.UTF_8
import java.nio.file.{Files, Path}
import java.util.Comparator

import scala.util.Using

import zio.{Scope, URIO, ZIO}
import zio.test.*

/**
 * Tests for loading and saving the settings.
 */
object SettingsSpec extends ZIOSpecDefault:

  /** A temporary directory that is deleted with everything in it when the scope closes. */
  private def directory: URIO[Scope, Path] =
    ZIO.acquireRelease(ZIO.succeedBlocking(Files.createTempDirectory("settings-spec"))): path =>
      ZIO.succeedBlocking:
        Using.resource(Files.walk(path))(_.sorted(Comparator.reverseOrder()).forEach(file => Files.delete(file)))

  /** Writes a properties file. */
  private def writeFile(file: Path, contents: String): URIO[Any, Unit] =
    ZIO.succeedBlocking(Files.writeString(file, contents, UTF_8)).unit

  override def spec: Spec[TestEnvironment & Scope, Any] = suite("SettingsSpec")(
    test("loads the names in the file"):
      for
        root <- directory
        file = root.resolve("settings.properties")
        _ <- writeFile(file, "light-aabbccddeeff=Desk\n")
        names <- ZIO.scoped(Settings.make(file).flatMap(_.get))
      yield assertTrue(names == Map("light-aabbccddeeff" -> "Desk"))
    ,
    test("starts empty when the file doesn't exist"):
      for
        root <- directory
        names <- ZIO.scoped(Settings.make(root.resolve("missing").resolve("settings.properties")).flatMap(_.get))
      yield assertTrue(names.isEmpty)
    ,
    test("starts empty and sets the file aside when it can't be read"):
      for
        root <- directory
        file = root.resolve("settings.properties")
        _ <- writeFile(file, "light-aabbccddeeff=\\uZZZZ\n")
        names <- ZIO.scoped(Settings.make(file).flatMap(_.get))
      yield assertTrue(
        names.isEmpty,
        Files.notExists(file),
        Files.exists(root.resolve("settings.properties.unreadable"))
      )
    ,
    test("creates the directory that holds the file when it saves"):
      for
        root <- directory
        file = root.resolve("missing").resolve("settings.properties")
        _ <- ZIO.scoped(Settings.make(file).flatMap(_.rename("room-1", Some("Kitchen"))))
        saved <- ZIO.scoped(Settings.make(file).flatMap(_.get))
      yield assertTrue(saved == Map("room-1" -> "Kitchen"))
  )
