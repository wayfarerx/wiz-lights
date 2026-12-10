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

/**
 * Tests for where lights were last seen and how the lights the settings describe are found.
 */
object PlacementSpec extends ZIOSpecDefault:

  /** A room. */
  private val room: Room = Room.from(1).toOption.get

  /** A group in the room. */
  private val group: Group = Group.from(2).toOption.get

  /** Returns a MAC address that ends with a digit. */
  private def light(digit: Int): MacAddress = MacAddress.from(s"aabbccddee0$digit").toOption.get

  override def spec: Spec[TestEnvironment & Scope, Any] = suite("PlacementSpec")(
    test("placements survive being stored and parsed"):
      val placements = Seq(Placement(room, None), Placement(room, Some(group)))
      assertTrue(
        placements.map(Placement.format) == Seq("1", "1/2"),
        placements.map(placement => Placement.parse(Placement.format(placement))) == placements.map(Some(_)),
        Placement.key(light(1)) == "light-aabbccddee01-location"
      )
    ,
    test("invalid placements don't parse"):
      assertTrue(Seq("", "0", "1/0", "x", "1/", "1/2/3").forall(Placement.parse(_).isEmpty))
    ,
    test("named, placed and grouped lights are described, with their placements"):
      val settings = Map(
        "light-aabbccddee01" -> "Desk",
        "light-aabbccddee02-location" -> "1/2",
        "light-aabbccddee03-location" -> "bogus",
        "virtual-1" -> "Group",
        "virtual-1-members" -> "light-aabbccddee04,room-1",
        "light-nope" -> "Not a light",
        "room-1" -> "Kitchen"
      )
      assertTrue(
        Placement.described(settings) == Map(
          light(1) -> None,
          light(2) -> Some(Placement(room, Some(group))),
          light(3) -> None,
          light(4) -> None
        )
      )
  )
