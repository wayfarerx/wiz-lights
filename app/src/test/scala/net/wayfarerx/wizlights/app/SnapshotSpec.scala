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

import java.nio.file.{Files, Path}
import java.util.Comparator

import scala.util.Using

import zio.{Scope, URIO, ZIO}
import zio.test.*

import model.{Brightness, Color, Light, MacAddress, Scene, Speed, Status, Temperature}

/**
 * Tests for saving and loading the state of lights.
 */
object SnapshotSpec extends ZIOSpecDefault:

  /** Returns a MAC address that ends with a digit. */
  private def mac(digit: Int): MacAddress = MacAddress.from(s"aabbccddee0$digit").toOption.get

  /** One status of each kind. */
  private val statuses: Seq[Status] = Seq(
    Status.Disabled,
    Status.White(Temperature.Warmest, Brightness.Brightest),
    Status.Custom(Color.Red, Brightness.Brightest),
    Status.Defined.Static(Scene.Static.Cozy, Brightness.Brightest),
    Status.Defined.Dynamic(Scene.Dynamic.Ocean, Speed.Medium, Brightness.Brightest)
  )

  /** A snapshot of one light with each kind of status, some with names. */
  private val snapshot = Snapshot(statuses.zipWithIndex.map: (status, index) =>
    Snapshot.Entry(mac(index), Option.when(index % 2 == 0)(s"Light $index"), status)
  )

  /** A temporary directory that is deleted with everything in it when the scope closes. */
  private def directory: URIO[Scope, Path] =
    ZIO.acquireRelease(ZIO.succeedBlocking(Files.createTempDirectory("snapshot-spec"))): path =>
      ZIO.succeedBlocking:
        Using.resource(Files.walk(path))(_.sorted(Comparator.reverseOrder()).forEach(file => Files.delete(file)))

  override def spec: Spec[TestEnvironment & Scope, Any] = suite("SnapshotSpec")(
    test("snapshots survive being encoded and decoded"):
      assertTrue(Snapshot.decode(Snapshot.encode(snapshot)) == Right(snapshot))
    ,
    test("snapshots record the version and leave out missing names"):
      val text = Snapshot.encode(Snapshot(Seq(Snapshot.Entry(mac(1), None, Status.Disabled))))
      assertTrue(text.contains("\"version\" : 1"), !text.contains("name"))
    ,
    test("only lights with a known status are captured, ordered by name and then MAC address"):
      val lights = Seq(
        Light(mac(3), Some(Status.Disabled), None),
        Light(mac(2), None, None),
        Light(mac(1), Some(Status.Disabled), None),
        Light(mac(4), Some(Status.Disabled), None)
      )
      val names = Map(mac(4) -> "Attic")
      assertTrue(Snapshot.of(lights, names.get).lights.map(_.macAddress) == Seq(mac(4), mac(1), mac(3)))
    ,
    test("files that aren't snapshots are rejected with a reason"):
      assertTrue(
        Snapshot.decode("not json").left.exists(_.startsWith("It isn't valid JSON")),
        Snapshot.decode("""{"lights": []}""") == Left("It isn't a WiZ Lights file."),
        Snapshot.decode("""{"version": 2, "lights": []}""").left.exists(_.contains("format 2")),
        Snapshot.decode("""{"version": 1, "lights": [{"macAddress": "nope", "status": {}}]}""")
          .left.exists(_.startsWith("It is malformed"))
      )
    ,
    test("the extension is added to file names that lack it"):
      val folder = Path.of("folder")
      assertTrue(
        Snapshot.withExtension(folder.resolve("Evening")) == folder.resolve("Evening.wiz-lights"),
        Snapshot.withExtension(folder.resolve("Evening.WIZ-LIGHTS")) == folder.resolve("Evening.WIZ-LIGHTS")
      )
    ,
    test("snapshots survive being written to and read from a file"):
      for
        root <- directory
        file = root.resolve("Evening.wiz-lights")
        written <- ZIO.succeedBlocking(Snapshot.write(file, snapshot))
        read <- ZIO.succeedBlocking(Snapshot.read(file))
        missing <- ZIO.succeedBlocking(Snapshot.read(root.resolve("missing.wiz-lights")))
      yield assertTrue(
        written == Right(()),
        read == Right(snapshot),
        missing == Left("The file doesn't exist."),
        Files.notExists(root.resolve("Evening.wiz-lights.tmp"))
      )
  )
