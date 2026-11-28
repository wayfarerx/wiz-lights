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

import java.net.InetAddress

import zio.Scope
import zio.test.*

import model.*

import RecordingNetwork.*

/**
 * Specifications for device states.
 */
object StateSpec extends ZIOSpecDefault:

  /** The MAC address of the device. */
  val target: MacAddress = mac("aabbccddeeff")

  /** The IP address of the device. */
  val address: InetAddress = ip("192.168.1.20")

  /** The other IP address of the device. */
  val moved: InetAddress = ip("192.168.1.21")

  /** An empty state. */
  val empty: State = State(target)

  /** A medium brightness. */
  val half: Brightness = brightness(50)

  /** Applies an update to an empty device at time 10 with a guard of 5. */
  def updated(update: Update, from: State = empty): State =
    from.merge(address, Changes.Updates(target, 10L, update, 5L))

  override def spec: Spec[TestEnvironment & Scope, Any] = suite("StateSpec")(
    suite("status")(
      test("is unknown until the state is known, and disabled when off") {
        assertTrue(empty.status.isEmpty, empty.copy(state = Some(false)).status.contains(Status.Disabled))
      },
      test("describes a scene, falling back to the brightest brightness and medium speed") {
        val on = empty.copy(state = Some(true))
        assertTrue(
          on.copy(scene = Some(Scene.Dynamic.Ocean)).status
            .contains(Status.Defined.Dynamic(Scene.Dynamic.Ocean, Speed.Medium, Brightness.Brightest)),
          on.copy(scene = Some(Scene.Static.Cozy), brightness = Some(half)).status
            .contains(Status.Defined.Static(Scene.Static.Cozy, half))
        )
      },
      test("describes a temperature, a color, or medium white") {
        val on = empty.copy(state = Some(true), brightness = Some(half))
        val red = color(255, 0, 0)
        assertTrue(
          on.copy(temperature = Some(Temperature.Warmest)).status.contains(Status.White(Temperature.Warmest, half)),
          on.copy(color = Some(red)).status.contains(Status.Custom(red, half)),
          on.status.contains(Status.White(Temperature.Medium, half))
        )
      }
    ),
    suite("settingsStale")(
      test("is true if settings were never read or are too old") {
        val read = empty.copy(settingsUpdatedAt = Some(100L))
        assertTrue(empty.settingsStale(0L, 10L), read.settingsStale(110L, 10L), !read.settingsStale(109L, 10L))
      }
    ),
    suite("needsRegistration")(
      test("is due if never registered or registered too long ago") {
        val registered = empty.copy(registration = Some(100L))
        assertTrue(
          empty.needsRegistration(0L, 0L, None),
          registered.needsRegistration(100L, 0L, None),
          !registered.needsRegistration(99L, 99L, None)
        )
      },
      test("is due if the device has not pushed since the silence cutoff") {
        val pushed = empty.copy(registration = Some(100L), pushedAt = Some(200L))
        val stale = empty.copy(registration = Some(300L), pushedAt = Some(200L))
        assertTrue(
          !pushed.needsRegistration(0L, 199L, None),
          pushed.needsRegistration(0L, 200L, None),
          !stale.needsRegistration(0L, 299L, None)
        )
      },
      test("is due if either end of the registration moved") {
        val registered = empty.copy(
          registration = Some(100L),
          inetAddress = Some(address),
          registeredIp = Some(address),
          registeredLocalIp = Some(LocalIp)
        )
        assertTrue(
          !registered.needsRegistration(0L, 0L, Some(LocalIp)),
          registered.copy(inetAddress = Some(moved)).needsRegistration(0L, 0L, None),
          registered.needsRegistration(0L, 0L, Some("192.168.1.3")),
          !registered.copy(registeredLocalIp = None).needsRegistration(0L, 0L, Some("192.168.1.3"))
        )
      }
    ),
    suite("merge")(
      test("records the latest push of a pushed pilot") {
        for
          first <- pilot(target, 10L, pushed = true)
          earlier <- pilot(target, 5L, pushed = true)
          once = empty.merge(address, first)
          twice = once.merge(address, earlier)
        yield assertTrue(once.pushedAt.contains(10L), twice.pushedAt.contains(10L))
      },
      test("records a registration") {
        val first = empty.merge(address, Changes.Registered(target, 10L, Some(LocalIp)))
        val second = first.copy(lastSeen = Some(20L)).merge(moved, Changes.Registered(target, 5L))
        assertTrue(
          first.registration.contains(10L),
          first.registeredIp.contains(address),
          first.registeredLocalIp.contains(LocalIp),
          first.lastSeen.contains(10L),
          second.inetAddress.contains(moved),
          second.registration.contains(10L),
          second.registeredIp.contains(moved),
          second.registeredLocalIp.contains(LocalIp),
          second.lastSeen.contains(20L)
        )
      },
      test("records settings") {
        for
          assigned <- Changes.Settings.make(target, 10L, Some(1), Some(2), Some("ESP"), Some("1.0"), Some(3), Some(4)).orDie
          unassigned <- Changes.Settings.make(target, 20L, homeId = Some(0)).orDie
          first = empty.merge(address, assigned)
          second = first.merge(address, unassigned)
        yield assertTrue(
          first.home == Home.from(1).toOption,
          first.room == Room.from(2).toOption,
          first.module == Module.from("ESP").toOption,
          first.firmware == Firmware.from("1.0").toOption,
          first.group == Group.from(3).toOption,
          first.device == Device.from(4).toOption,
          first.settingsUpdatedAt.contains(10L),
          second.home.isEmpty,
          second.room == first.room,
          second.module == first.module,
          second.settingsUpdatedAt.contains(20L),
          second.lastSeen.contains(20L)
        )
      },
      test("only marks the device seen for settings older than the ones it has") {
        for
          newer <- settings(target, 20L)
          older <- Changes.Settings.make(target, 10L, homeId = Some(1)).orDie
          current = empty.merge(address, newer)
          unseen = empty.copy(settingsUpdatedAt = Some(20L)).merge(address, older)
          seen = current.copy(lastSeen = Some(5L)).merge(moved, older)
        yield assertTrue(
          unseen.lastSeen.contains(10L),
          unseen.home.isEmpty,
          unseen.inetAddress.isEmpty,
          seen.lastSeen.contains(10L),
          seen.inetAddress.contains(address),
          seen.settingsUpdatedAt.contains(20L)
        )
      },
      test("only marks the device seen for state older than the state it has") {
        for
          older <- pilot(target, 5L, state = false)
          unseen = empty.copy(updatedAt = Some(10L)).merge(address, older)
          seen = empty.copy(updatedAt = Some(10L), lastSeen = Some(20L))
            .merge(address, Changes.Updates(target, 5L, Update.Enabled(true)))
        yield assertTrue(unseen.lastSeen.contains(5L), unseen.state.isEmpty, seen.lastSeen.contains(20L), seen.state.isEmpty)
      },
      test("applies updates and guards them") {
        val dynamic = updated(Update.Scene(Scene.Dynamic.Ocean))
        val red = color(255, 0, 0)
        assertTrue(
          updated(Update.Enabled(false)).state.contains(false),
          updated(Update.Brightness(half)).brightness.contains(half),
          updated(Update.Brightness(half)).state.contains(true),
          updated(Update.Temperature(Temperature.Warmest), dynamic).temperature.contains(Temperature.Warmest),
          updated(Update.Temperature(Temperature.Warmest), dynamic).scene.isEmpty,
          updated(Update.Color(red), dynamic).color.contains(red),
          updated(Update.Color(red), dynamic).scene.isEmpty,
          dynamic.scene.contains(Scene.Dynamic.Ocean),
          dynamic.speed.contains(Speed.Medium),
          updated(Update.Scene(Scene.Dynamic.Ocean), empty.copy(speed = Some(speed(20)))).speed.contains(speed(20)),
          updated(Update.Scene(Scene.Static.Cozy), dynamic).speed.isEmpty,
          updated(Update.Scene(Scene.Static.Cozy), dynamic).scene.contains(Scene.Static.Cozy),
          updated(Update.Dynamic(Scene.Dynamic.Party, speed(30))).speed.contains(speed(30)),
          updated(Update.Speed(speed(40)), dynamic).speed.contains(speed(40)),
          updated(Update.Speed(speed(40))).speed.isEmpty,
          dynamic.inetAddress.contains(address),
          dynamic.updatedAt.contains(10L),
          dynamic.authoritativeUntil.contains(15L)
        )
      },
      test("applies status updates") {
        val red = color(255, 0, 0)
        def status(s: Status): Option[Status] = updated(Update.Status(s)).status
        assertTrue(
          status(Status.Disabled).contains(Status.Disabled),
          status(Status.White(Temperature.Coolest, half)).contains(Status.White(Temperature.Coolest, half)),
          status(Status.Defined.Static(Scene.Static.Focus, half)).contains(Status.Defined.Static(Scene.Static.Focus, half)),
          status(Status.Defined.Dynamic(Scene.Dynamic.Forest, speed(50), half))
            .contains(Status.Defined.Dynamic(Scene.Dynamic.Forest, speed(50), half)),
          status(Status.Custom(red, half)).contains(Status.Custom(red, half))
        )
      },
      test("ignores conflicting reports while guarded, unless they come from elsewhere") {
        val guarded = updated(Update.Brightness(half))
        for
          unnamed <- pilot(target, 11L, state = false)
          heartbeat <- pilot(target, 11L, state = false, src = Some("hb"))
          udp <- pilot(target, 11L, state = false, src = Some("udp"))
          app <- pilot(target, 11L, state = false, src = Some("wfa"))
          late <- pilot(target, 20L, state = false, src = Some("udp"))
          ignored = guarded.merge(moved, unnamed)
        yield assertTrue(
          ignored.state.contains(true),
          ignored.inetAddress.contains(moved),
          ignored.signal.contains(Signal.Good),
          ignored.lastSeen.contains(11L),
          guarded.copy(lastSeen = Some(30L)).merge(address, unnamed).lastSeen.contains(30L),
          guarded.merge(address, heartbeat).state.contains(true),
          guarded.merge(address, udp).state.contains(true),
          guarded.merge(address, app).state.contains(false),
          guarded.merge(address, app).authoritativeUntil.isEmpty,
          guarded.merge(address, late).state.contains(false),
          guarded.merge(address, late).authoritativeUntil.contains(15L)
        )
      },
      test("reads scenes from reported state") {
        for
          dynamic <- Changes.Pilot.make(target, 1L, -50, true, sceneId = Some(1), speed = Some(20)).orDie
          noSpeed <- Changes.Pilot.make(target, 1L, -50, true, sceneId = Some(1)).orDie
          static <- Changes.Pilot.make(target, 1L, -50, true, sceneId = Some(6), dimming = Some(50)).orDie
        yield assertTrue(
          empty.merge(address, dynamic).speed.contains(speed(20)),
          empty.copy(speed = Some(speed(30))).merge(address, noSpeed).speed.contains(speed(30)),
          empty.merge(address, noSpeed).speed.contains(Speed.Medium),
          empty.merge(address, noSpeed).brightness.contains(Brightness.Brightest),
          empty.copy(brightness = Some(brightness(20))).merge(address, noSpeed).brightness.contains(brightness(20)),
          empty.merge(address, static).status.contains(Status.Defined.Static(Scene.Static.Cozy, half)),
          empty.merge(address, static).speed.isEmpty
        )
      },
      test("reads colors and temperatures from reported state") {
        def reported(
          temp: Option[Int] = None,
          r: Option[Int] = None,
          c: Option[Int] = None,
          w: Option[Int] = None
        ) = Changes.Pilot.make(target, 1L, -50, true, temp = temp, r = r, c = c, w = w).orDie.map(empty.merge(address, _))
        for
          red <- reported(r = Some(255), temp = Some(3000))
          warm <- reported(r = Some(0), temp = Some(3000))
          cool <- reported(c = Some(255))
          warmest <- reported(w = Some(255))
          mixed <- reported(c = Some(128), w = Some(128))
          black <- reported(r = Some(0))
        yield assertTrue(
          red.color.contains(color(255, 0, 0)),
          red.temperature.isEmpty,
          warm.temperature.contains(temperature(3000)),
          warm.color.isEmpty,
          cool.temperature.contains(Temperature.Coolest),
          warmest.temperature.contains(Temperature.Warmest),
          mixed.temperature.contains(temperature(4350)),
          black.color.contains(color(0, 0, 0)),
          black.temperature.isEmpty
        )
      },
      test("keeps the mode it has when the report names none") {
        val dynamic = empty.copy(scene = Some(Scene.Dynamic.Ocean), speed = Some(speed(30)))
        val static = empty.copy(scene = Some(Scene.Static.Cozy), temperature = Some(Temperature.Warmest))
        for
          faster <- Changes.Pilot.make(target, 1L, -50, true, speed = Some(40)).orDie
          plain <- Changes.Pilot.make(target, 1L, -50, true).orDie
        yield assertTrue(
          dynamic.merge(address, faster).speed.contains(speed(40)),
          dynamic.merge(address, plain).speed.contains(speed(30)),
          dynamic.merge(address, plain).scene.contains(Scene.Dynamic.Ocean),
          static.merge(address, faster).speed.isEmpty,
          static.merge(address, faster).temperature.contains(Temperature.Warmest),
          static.merge(address, plain).updatedAt.contains(1L)
        )
      }
    ),
    suite("toLight")(
      test("describes the light, including its info if it has an IPv4 address") {
        val state = empty.copy(
          inetAddress = Some(address),
          signal = Some(Signal.Fair),
          home = Home.from(1).toOption,
          room = Room.from(2).toOption,
          module = Module.from("ESP").toOption,
          firmware = Firmware.from("1.0").toOption,
          group = Group.from(3).toOption,
          device = Device.from(4).toOption,
          state = Some(false)
        )
        assertTrue(
          state.toLight == Light(
            target,
            Some(Status.Disabled),
            Some(Info(ipAddress("192.168.1.20"), Some(Signal.Fair), state.home, state.room, state.module,
              state.firmware, state.group, state.device))
          ),
          empty.toLight == Light(target, None, None),
          empty.copy(inetAddress = Some(ip("::1"))).toLight.info.isEmpty
        )
      }
    )
  )
