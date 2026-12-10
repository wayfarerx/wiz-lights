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

import model.{Group, MacAddress, Room}

/**
 * Where a light was last seen: its room and, if it had one, its group within that room.
 *
 * @param room  The ID of the room the light was in.
 * @param group The ID of the group the light was in, if any.
 */
final case class Placement(room: Room, group: Option[Group])

/**
 * Definitions associated with placements, and how the lights the settings describe are found.
 *
 * A light's placement is stored under `light-<MAC address>-location`, as `<room>` or `<room>/<group>`.
 */
object Placement:

  /** The key a light's name is stored under. */
  private val NameKey = """light-([^-]+)""".r

  /** The key a light's placement is stored under. */
  private val LocationKey = """light-([^-]+)-location""".r

  /** A stored placement. */
  private val Value = """(\d+)(?:/(\d+))?""".r

  /**
   * Returns the key a light's placement is stored under.
   *
   * @param macAddress The MAC address of the light.
   * @return The key its placement is stored under.
   */
  def key(macAddress: MacAddress): String = s"light-$macAddress-location"

  /**
   * Formats a placement for storage.
   *
   * @param placement The placement to format.
   * @return The stored form of the placement.
   */
  def format(placement: Placement): String =
    placement.group.fold(s"${placement.room}")(group => s"${placement.room}/$group")

  /**
   * Parses a stored placement.
   *
   * @param value The stored form of a placement.
   * @return The placement, or none if the value isn't a valid one.
   */
  def parse(value: String): Option[Placement] = value.trim match
    case Value(room, group) =>
      for
        roomId <- room.toIntOption.flatMap(Room.from(_).toOption)
        groupId <- Option(group).fold(Some(None))(_.toIntOption.flatMap(Group.from(_).toOption).map(Some(_)))
      yield Placement(roomId, groupId)
    case _ => None

  /**
   * Finds every light the settings describe: those with a name, a placement, or a place in a virtual group.
   *
   * @param settings The settings, by key.
   * @return The last placement of each light the settings describe, or none if it has no valid one, by MAC address.
   */
  def described(settings: Map[String, String]): Map[MacAddress, Option[Placement]] =
    val named = settings.keys.collect:
      case NameKey(macAddress) => MacAddress.from(macAddress).toOption
    val members = VirtualGroup.load(settings).flatMap(_.members).collect:
      case VirtualGroup.Member.LightMember(macAddress) => Some(macAddress)
    val placed = settings.toSeq.collect:
      case (LocationKey(macAddress), value) => MacAddress.from(macAddress).toOption.map(_ -> parse(value))
    (named ++ members).flatten.map(_ -> None).toMap ++ placed.flatten
