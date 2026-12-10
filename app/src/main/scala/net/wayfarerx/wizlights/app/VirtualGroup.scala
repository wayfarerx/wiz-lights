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
 * A named collection of rooms, groups and lights that the user controls together.
 *
 * Members are held by reference: a room or group member stands for whichever lights are in that room or group at the
 * time, and a light member for that light wherever it is.
 *
 * @param id      The ID of the virtual group, unique among virtual groups.
 * @param name    The name of the virtual group.
 * @param members The rooms, groups and lights in the virtual group, in the order they were added, each only once.
 */
final case class VirtualGroup(id: Int, name: String, members: Seq[VirtualGroup.Member])

/**
 * Definitions associated with virtual groups, and how they are stored in the settings.
 *
 * A virtual group is stored under two keys: its name under `virtual-<id>`, and its members under
 * `virtual-<id>-members`, as a comma-separated list of the keys their names are stored under. A virtual group exists
 * while its name key does.
 */
object VirtualGroup:

  /** The key a virtual group's name is stored under. */
  private val NameKey = """virtual-(\d+)""".r

  /**
   * Returns the key a virtual group's name is stored under.
   *
   * @param id The ID of the virtual group.
   * @return The key its name is stored under.
   */
  def nameKey(id: Int): String = s"virtual-$id"

  /**
   * Returns the key a virtual group's members are stored under.
   *
   * @param id The ID of the virtual group.
   * @return The key its members are stored under.
   */
  def membersKey(id: Int): String = s"virtual-$id-members"

  /**
   * Returns true if a key is the one a virtual group's name is stored under.
   *
   * @param key The key to check.
   * @return True if the key holds the name of a virtual group.
   */
  def isNameKey(key: String): Boolean = NameKey.matches(key)

  /**
   * Finds the virtual groups in the settings, ignoring members that can't be parsed.
   *
   * @param settings The settings, by key.
   * @return The virtual groups in the settings, in order of their IDs.
   */
  def load(settings: Map[String, String]): Seq[VirtualGroup] =
    settings.toSeq
      .collect:
        case (NameKey(digits), name) if digits.toIntOption.isDefined =>
          val id = digits.toInt
          val members = settings.get(membersKey(id)).toSeq
            .flatMap(_.split(','))
            .map(_.trim)
            .flatMap(Member.parse)
            .distinct
          VirtualGroup(id, name, members)
      .sortBy(_.id)

  /**
   * Returns the settings that store a virtual group.
   *
   * @param group The virtual group to store.
   * @return The settings that store it, by key.
   */
  def settings(group: VirtualGroup): Map[String, String] =
    Map(nameKey(group.id) -> group.name, membersKey(group.id) -> group.members.map(_.key).mkString(","))

  /**
   * A room, group or light in a virtual group.
   */
  enum Member:

    /**
     * Every light in a room, including the lights in its groups.
     *
     * @param room The ID of the room.
     */
    case RoomMember(room: Room)

    /**
     * Every light in a group within a room.
     *
     * @param room  The ID of the room the group is in.
     * @param group The ID of the group.
     */
    case GroupMember(room: Room, group: Group)

    /**
     * A single light.
     *
     * @param macAddress The MAC address of the light.
     */
    case LightMember(macAddress: MacAddress)

    /** The key this member's name is stored under, which also identifies it in a virtual group's members. */
    def key: String = this match
      case RoomMember(room) => s"room-$room"
      case GroupMember(room, group) => s"group-$room-$group"
      case LightMember(macAddress) => s"light-$macAddress"

  /**
   * Factory for members.
   */
  object Member:

    /** The key of a room member. */
    private val RoomKey = """room-(\d+)""".r

    /** The key of a group member. */
    private val GroupKey = """group-(\d+)-(\d+)""".r

    /** The key of a light member. */
    private val LightKey = """light-(.+)""".r

    /**
     * Parses a member from the key its name is stored under.
     *
     * @param key The key to parse.
     * @return The member the key identifies, or none if it doesn't identify a valid one.
     */
    def parse(key: String): Option[Member] = key match
      case RoomKey(room) => room.toIntOption.flatMap(Room.from(_).toOption).map(RoomMember(_))
      case GroupKey(room, group) =>
        for
          roomId <- room.toIntOption.flatMap(Room.from(_).toOption)
          groupId <- group.toIntOption.flatMap(Group.from(_).toOption)
        yield GroupMember(roomId, groupId)
      case LightKey(macAddress) => MacAddress.from(macAddress).toOption.map(LightMember(_))
      case _ => None
