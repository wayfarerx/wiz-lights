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
package ui

import scala.collection.mutable

import zio.Scope
import zio.test.*

import model.{MacAddress, Room}
import VirtualGroup.Member

/**
 * Tests for the names and virtual groups shared by the views.
 */
object PreferencesSpec extends ZIOSpecDefault:

  /** A room member. */
  private val room: Member = Member.RoomMember(Room.from(1).toOption.get)

  /** A light member. */
  private val light: Member = Member.LightMember(MacAddress.from("aabbccddeeff").toOption.get)

  /**
   * Creates preferences that record the settings they save and count their notifications.
   *
   * @param initial The settings to start with.
   * @return The preferences, the settings they saved and how many times they notified.
   */
  private def recording(
    initial: Map[String, String] = Map.empty
  ): (Preferences, mutable.ArrayBuffer[(String, Option[String])], () => Int) =
    val saved = mutable.ArrayBuffer.empty[(String, Option[String])]
    val preferences = Preferences(initial, (key, value) => saved += key -> value)
    var notified = 0
    preferences.onChanged(() => notified += 1)
    (preferences, saved, () => notified)

  override def spec: Spec[TestEnvironment & Scope, Any] = suite("PreferencesSpec")(
    test("creates groups with unique names and IDs, and saves them"):
      val (preferences, saved, notified) = recording()
      val first = preferences.createGroup(Seq(room, room))
      val second = preferences.createGroup(Seq.empty)
      assertTrue(
        first == VirtualGroup(1, "New Group", Seq(room)),
        second == VirtualGroup(2, "New Group 2", Seq.empty),
        preferences.virtualGroups == Seq(first, second),
        saved.toMap == Map(
          "virtual-1" -> Some("New Group"),
          "virtual-1-members" -> Some("room-1"),
          "virtual-2" -> Some("New Group 2"),
          "virtual-2-members" -> Some("")
        ),
        notified() == 2
      )
    ,
    test("adds, removes and replaces members"):
      val (preferences, _, _) = recording()
      val id = preferences.createGroup(Seq.empty).id
      preferences.addMembers(id, Seq(light, room, light))
      val added = preferences.virtualGroup(id).map(_.members)
      preferences.removeMembers(id, Seq(light))
      val removed = preferences.virtualGroup(id).map(_.members)
      preferences.setMembers(id, Seq(light, room))
      val replaced = preferences.virtualGroup(id).map(_.members)
      assertTrue(
        added.contains(Seq(light, room)),
        removed.contains(Seq(room)),
        replaced.contains(Seq(room, light))
      )
    ,
    test("deletes groups and their settings"):
      val (preferences, saved, _) = recording(Map("virtual-4" -> "Upstairs", "virtual-4-members" -> "room-1"))
      preferences.deleteGroups(Seq(4))
      assertTrue(
        preferences.virtualGroups.isEmpty,
        saved.toMap == Map("virtual-4" -> None, "virtual-4-members" -> None)
      )
    ,
    test("renames items, but never removes a group's name"):
      val (preferences, saved, notified) = recording(Map("virtual-1" -> "Upstairs"))
      preferences.rename("room-1", Some("Kitchen"))
      preferences.rename("room-1", Some("Kitchen"))
      preferences.rename("virtual-1", None)
      preferences.rename("virtual-1", Some("Downstairs"))
      assertTrue(
        preferences.name("room-1").contains("Kitchen"),
        preferences.virtualGroups.map(_.name) == Seq("Downstairs"),
        saved.toSeq == Seq("room-1" -> Some("Kitchen"), "virtual-1" -> Some("Downstairs")),
        notified() == 2
      )
  )
