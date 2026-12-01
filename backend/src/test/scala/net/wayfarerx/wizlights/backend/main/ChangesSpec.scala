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
package backend
package main

import zio.Scope
import zio.test.*

import model.*
import protocol.*

import RecordingNetwork.*

/**
 * Specifications for device changes.
 */
object ChangesSpec extends ZIOSpecDefault:

  /** The MAC address of the device. */
  val target: MacAddress = mac("aabbccddeeff")

  override def spec: Spec[TestEnvironment & Scope, Any] = suite("ChangesSpec")(
    suite("Registered and Updates")(
      test("default their optional fields") {
        val registered = Changes.Registered(target, 1L)
        val updates = Changes.Updates(target, 2L, Update.Enabled(true))
        assertTrue(
          registered.localIp.isEmpty,
          registered.macAddress == target,
          registered.timestamp == 1L,
          updates.guardDurationMillis == 2000L,
          updates.macAddress == target,
          updates.timestamp == 2L
        )
      }
    ),
    suite("Settings")(
      test("from reads a first beat payload") {
        val payload = FirstBeatResponsePayload(
          "AABBCCDDEEFF",
          homeId = Some(1),
          roomId = Some(2),
          moduleName = Some("ESP01"),
          fwVersion = Some("1.2.3"),
          groupId = Some(3),
          typeId = Some(4)
        )
        for settings <- Changes.Settings.from(payload, 5L)
        yield assertTrue(
          settings.macAddress == target,
          settings.timestamp == 5L,
          settings.home.contains(Home.from(1).toOption),
          settings.room.contains(Room.from(2).toOption),
          settings.module == Module.from("ESP01").toOption,
          settings.firmware == Firmware.from("1.2.3").toOption,
          settings.group.contains(Group.from(3).toOption),
          settings.device == Device.from(4).toOption
        )
      },
      test("from reads a getSystemConfig payload") {
        val payload = GetSystemConfigResponsePayload("aabbccddeeff", homeId = Some(0), roomId = Some(-1))
        for settings <- Changes.Settings.from(payload, 6L)
        yield assertTrue(
          settings.home.contains(None),
          settings.room.contains(None),
          settings.group.isEmpty,
          settings.module.isEmpty,
          settings.firmware.isEmpty,
          settings.device.isEmpty
        )
      },
      test("make drops invalid metadata") {
        for settings <- Changes.Settings.make(target, 0L, moduleName = Some(" "), fwVersion = Some(""), typeId = Some(-1))
        yield assertTrue(settings.module.isEmpty, settings.firmware.isEmpty, settings.device.isEmpty)
      },
      test("make rejects an invalid MAC address") {
        for exit <- Changes.Settings.make("nope", 0L).exit
        yield assertTrue(exit.isFailure)
      }
    ),
    suite("Pilot")(
      test("from reads a getPilot payload") {
        val payload = GetPilotResponsePayload(
          "aabbccddeeff",
          -50,
          state = true,
          dimming = Some(50),
          sceneId = Some(1),
          speed = Some(100),
          temp = Some(3000),
          r = Some(1),
          g = Some(2),
          b = Some(3),
          c = Some(4),
          w = Some(5)
        )
        for pilot <- Changes.Pilot.from(payload, 7L)
        yield assertTrue(
          pilot.macAddress == target,
          pilot.timestamp == 7L,
          pilot.signal == Signal.Good,
          pilot.state,
          pilot.brightness.contains(brightness(50)),
          pilot.scene.contains(Scene.Dynamic.Ocean),
          pilot.speed.contains(speed(100)),
          pilot.temperature.contains(temperature(3000)),
          pilot.color.contains(color(1, 2, 3, 4, 5)),
          pilot.source.isEmpty,
          !pilot.pushed
        )
      },
      test("from reads a syncPilot payload, attributing it to sync if it names no source") {
        val unnamed = SyncPilotResponsePayload("aabbccddeeff", -80, state = false)
        val named = SyncPilotResponsePayload("aabbccddeeff", -80, state = false, src = Some("wfa"))
        for
          fromSync <- Changes.Pilot.from(unnamed, 8L)
          fromApp <- Changes.Pilot.from(named, 8L)
        yield assertTrue(
          fromSync.source.contains(source("sync")),
          fromSync.pushed,
          fromSync.signal == Signal.Poor,
          !fromSync.state,
          fromApp.source.contains(Source.App)
        )
      },
      test("make clamps values into range and ignores zeros") {
        for
          low <- Changes.Pilot.make(target, 0L, -70, true, dimming = Some(0), speed = Some(1), temp = Some(1000))
          high <- Changes.Pilot.make(target, 0L, -70, true, dimming = Some(500), speed = Some(999), temp = Some(9999))
          zero <- Changes.Pilot.make(target, 0L, -70, true, sceneId = Some(0), speed = Some(0), temp = Some(0))
        yield assertTrue(
          low.brightness.contains(Brightness.Dimmest),
          low.speed.contains(Speed.Slowest),
          low.temperature.contains(Temperature.Warmest),
          high.brightness.contains(Brightness.Brightest),
          high.speed.contains(Speed.Fastest),
          high.temperature.contains(Temperature.Coolest),
          zero.scene.isEmpty,
          zero.speed.isEmpty,
          zero.temperature.isEmpty,
          zero.color.isEmpty,
          low.signal == Signal.Fair
        )
      },
      test("make defaults missing color components to zero and clamps the rest") {
        for pilot <- Changes.Pilot.make(target, 0L, -50, true, r = Some(300), w = Some(-5))
        yield assertTrue(pilot.color.contains(color(255, 0, 0)))
      },
      test("make drops an unknown scene and a blank source") {
        for pilot <- Changes.Pilot.make(target, 0L, -50, true, sceneId = Some(999), src = Some(" "))
        yield assertTrue(pilot.scene.isEmpty, pilot.source.isEmpty)
      },
      test("make rejects an invalid MAC address") {
        for exit <- Changes.Pilot.make("nope", 0L, -50, true).exit
        yield assertTrue(exit.isFailure)
      }
    )
  )
