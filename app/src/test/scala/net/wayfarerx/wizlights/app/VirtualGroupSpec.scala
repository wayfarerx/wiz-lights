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

import zio.Scope
import zio.test.*

import model.{Group, MacAddress, Room}
import VirtualGroup.Member

/**
 * Tests for virtual groups and how they are stored in the settings.
 */
object VirtualGroupSpec extends ZIOSpecDefault:

  /** A room. */
  private val room: Room = Room.from(1).toOption.get

  /** A group in the room. */
  private val group: Group = Group.from(2).toOption.get

  /** A light. */
  private val light: MacAddress = MacAddress.from("aabbccddeeff").toOption.get

  /** One member of each kind. */
  private val members = Seq(Member.RoomMember(room), Member.GroupMember(room, group), Member.LightMember(light))

  override def spec: Spec[TestEnvironment & Scope, Any] = suite("VirtualGroupSpec")(
    test("members are keyed like their names"):
      assertTrue(
        members.map(_.key) == Seq("room-1", "group-1-2", "light-aabbccddeeff"),
        members.map(member => Member.parse(member.key)) == members.map(Some(_))
      )
    ,
    test("invalid member keys don't parse"):
      assertTrue(Seq("room-0", "room-x", "group-1", "light-nope", "virtual-1", "").forall(Member.parse(_).isEmpty))
    ,
    test("virtual groups survive being stored and loaded"):
      val groups = Seq(VirtualGroup(1, "Downstairs", members), VirtualGroup(3, "Empty", Seq.empty))
      assertTrue(VirtualGroup.load(groups.flatMap(VirtualGroup.settings).toMap ++ Map("room-1" -> "Kitchen")) == groups)
    ,
    test("loading skips invalid and duplicate members, and members without a group"):
      val settings = Map(
        "virtual-1" -> "Mixed",
        "virtual-1-members" -> "room-1, bogus,room-1,,light-aabbccddeeff",
        "virtual-2-members" -> "room-1"
      )
      assertTrue(
        VirtualGroup.load(settings) ==
          Seq(VirtualGroup(1, "Mixed", Seq(Member.RoomMember(room), Member.LightMember(light))))
      )
    ,
    test("only virtual group name keys are recognized"):
      assertTrue(
        VirtualGroup.isNameKey("virtual-12"),
        !VirtualGroup.isNameKey("virtual-12-members"),
        !VirtualGroup.isNameKey("room-1")
      )
  )
