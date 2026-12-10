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
import java.nio.file.{Files, Path}

import scala.util.Try
import scala.util.control.NonFatal

import io.circe.{Decoder, Encoder, Json}
import io.circe.parser.parse
import io.circe.syntax.*

import model.{Light, MacAddress, Status}

/**
 * The state of a set of lights, as saved to and loaded from a `.wiz-lights` file.
 *
 * The file is JSON: an object with the format's `version` and a `lights` array, each element of which holds a light's
 * `macAddress`, its `status` as the API encodes it, and, for people reading the file, the `name` the user gave it, if
 * any. Names are ignored when the file is loaded.
 *
 * {{{
 * {
 *   "version" : 1,
 *   "lights" : [
 *     { "macAddress" : "aabbccddeeff", "name" : "Desk", "status" : { "brightness" : 80, "temperature" : 2700 } }
 *   ]
 * }
 * }}}
 *
 * @param lights The state of each light, in the order they are written.
 */
final case class Snapshot(lights: Seq[Snapshot.Entry])

/**
 * Definitions associated with snapshots, and how they are read from and written to files.
 */
object Snapshot:

  /** The extension of snapshot files, without its dot. */
  val Extension = "wiz-lights"

  /** The version of the file format this application writes and reads. */
  val Version = 1

  /**
   * The state of one light.
   *
   * @param macAddress The MAC address of the light.
   * @param name       The name the user gave the light, if any, which is only there for people reading the file.
   * @param status     The status of the light.
   */
  final case class Entry(macAddress: MacAddress, name: Option[String], status: Status)

  /**
   * Captures the state of the lights whose status is known, ordered by name and then by MAC address.
   *
   * @param lights The lights to capture.
   * @param nameOf Returns the name the user gave a light, if any.
   * @return The snapshot of the lights.
   */
  def of(lights: Iterable[Light], nameOf: MacAddress => Option[String]): Snapshot =
    Snapshot:
      lights.toSeq
        .flatMap(light => light.status.map(Entry(light.macAddress, nameOf(light.macAddress), _)))
        .sortBy(entry => (entry.name.getOrElse("￿").toLowerCase, entry.macAddress: String))

  /**
   * Encodes a snapshot as indented JSON.
   *
   * @param snapshot The snapshot to encode.
   * @return The JSON text.
   */
  def encode(snapshot: Snapshot): String =
    snapshot.asJson.deepDropNullValues.spaces2

  /**
   * Decodes a snapshot from JSON text.
   *
   * @param text The JSON text.
   * @return The snapshot, or a description of what is wrong with the text.
   */
  def decode(text: String): Either[String, Snapshot] =
    parse(text).left.map(failure => s"It isn't valid JSON: ${failure.message}").flatMap: json =>
      json.hcursor.get[Int]("version").left.map(_ => "It isn't a WiZ Lights file.").flatMap: version =>
        if version != Version then Left(s"It was saved in format $version, but only format $Version can be opened.")
        else json.as[Snapshot].left.map(failure => s"It is malformed: ${failure.getMessage}.")

  /**
   * Returns a path that ends with the snapshot file extension, adding it if it is missing.
   *
   * @param path The path chosen for a snapshot file.
   * @return The path with the snapshot file extension.
   */
  def withExtension(path: Path): Path =
    val name = path.getFileName.toString
    if name.toLowerCase.endsWith(s".$Extension") then path else path.resolveSibling(s"$name.$Extension")

  /**
   * Writes a snapshot to a file, replacing it atomically if it exists.
   *
   * @param file     The file to write.
   * @param snapshot The snapshot to write.
   * @return Nothing, or the reason the file couldn't be written.
   */
  def write(file: Path, snapshot: Snapshot): Either[String, Unit] =
    Try:
      val temporary = file.resolveSibling(s"${file.getFileName}.tmp")
      try
        Files.writeString(temporary, encode(snapshot) + "\n", UTF_8)
        Files.move(temporary, file, REPLACE_EXISTING, ATOMIC_MOVE)
      catch case NonFatal(thrown) =>
        Files.deleteIfExists(temporary)
        throw thrown
      ()
    .toEither.left.map(reason)

  /**
   * Reads a snapshot from a file.
   *
   * @param file The file to read.
   * @return The snapshot, or a description of why it couldn't be read.
   */
  def read(file: Path): Either[String, Snapshot] =
    Try(Files.readString(file, UTF_8)).toEither.left.map(reason).flatMap(decode)

  /**
   * Describes why a file couldn't be read or written.
   *
   * @param thrown The failure.
   * @return A description of the failure.
   */
  private def reason(thrown: Throwable): String = thrown match
    case _: java.nio.file.NoSuchFileException => "The file doesn't exist."
    case _: java.nio.file.AccessDeniedException => "You don't have permission to use the file."
    case io: IOException => Option(io.getMessage).getOrElse("The file couldn't be used.")
    case other => other.toString

  /** The circe encoder for light entries. */
  private given Encoder[Entry] = entry =>
    Json.obj(
      "macAddress" -> entry.macAddress.asJson,
      "name" -> entry.name.asJson,
      "status" -> entry.status.asJson
    )

  /** The circe decoder for light entries. */
  private given Decoder[Entry] =
    Decoder.forProduct3[Entry, MacAddress, Option[String], Status]("macAddress", "name", "status")(Entry.apply)

  /** The circe encoder for snapshots. */
  private given Encoder[Snapshot] = snapshot =>
    Json.obj("version" -> Version.asJson, "lights" -> snapshot.lights.asJson)

  /** The circe decoder for snapshots. */
  private given Decoder[Snapshot] =
    Decoder.forProduct1[Snapshot, Seq[Entry]]("lights")(Snapshot.apply)
