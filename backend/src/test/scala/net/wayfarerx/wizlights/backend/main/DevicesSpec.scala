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

import zio.{Chunk, Scope, ZIO}
import zio.test.*

import model.*

import RecordingNetwork.*

/**
 * Specifications for the known devices.
 */
object DevicesSpec extends ZIOSpecDefault:

  /** The MAC address of the first device. */
  val first: MacAddress = mac("aabbccddee01")

  /** The MAC address of the second device. */
  val second: MacAddress = mac("aabbccddee02")

  /** The IP address of the first device. */
  val firstIp: InetAddress = ip("192.168.1.31")

  /** The IP address of the second device. */
  val secondIp: InetAddress = ip("192.168.1.32")

  override def spec: Spec[TestEnvironment & Scope, Any] = suite("DevicesSpec")(
    test("queries find devices by MAC and IP address") {
      for
        devices <- Devices.make
        _ <- settings(first, 1L).flatMap(devices.merge(firstIp, _))
        _ <- pilot(second, 2L, pushed = true).flatMap(devices.merge(secondIp, _))
        snapshot <- devices.snapshot
        byIp <- devices.macAddressOf(secondIp)
        unknownIp <- devices.macAddressOf(ip("192.168.1.99"))
        ipOf <- devices.inetAddressOf(first)
        unknownMac <- devices.inetAddressOf(mac("aabbccddee03"))
        ips <- devices.inetAddressesOf(List(first, second, mac("aabbccddee03")))
        pushedBefore <- devices.pushedSince(second, 1L)
        pushedAfter <- devices.pushedSince(second, 2L)
        neverPushed <- devices.pushedSince(first, 0L)
      yield assertTrue(
        snapshot.keySet == Set(first, second),
        byIp.contains(second),
        unknownIp.isEmpty,
        ipOf.contains(firstIp),
        unknownMac.isEmpty,
        ips == Map(first -> firstIp, second -> secondIp),
        pushedBefore,
        !pushedAfter,
        !neverPushed
      )
    },
    test("merge takes the IP address from any other device that had it") {
      for
        devices <- Devices.make
        _ <- settings(first, 1L).flatMap(devices.merge(firstIp, _))
        _ <- settings(second, 1L).flatMap(devices.merge(secondIp, _))
        _ <- settings(second, 2L).flatMap(devices.merge(firstIp, _))
        snapshot <- devices.snapshot
      yield assertTrue(snapshot(first).inetAddress.isEmpty, snapshot(second).inetAddress.contains(firstIp))
    },
    test("subscribe streams the known lights and then their changes") {
      for
        devices <- Devices.make
        _ <- pilot(second, 1L).flatMap(devices.merge(secondIp, _))
        _ <- pilot(first, 1L).flatMap(devices.merge(firstIp, _))
        stream <- devices.subscribe
        initial <- stream.take(2).runCollect
        _ <- pilot(first, 2L, state = false).flatMap(devices.merge(firstIp, _, Some(Source.App)))
        _ <- pilot(first, 3L, state = false).flatMap(devices.merge(firstIp, _))
        _ <- pilot(first, 4L, state = true).flatMap(devices.merge(firstIp, _, publish = false))
        changed <- stream.take(1).runCollect
      yield assertTrue(
        initial.map(_._1.macAddress) == Chunk(first, second),
        initial.forall(_._2.isEmpty),
        changed == Chunk(Light(first, Some(Status.Disabled), Some(Info(ipAddress("192.168.1.31"), Some(Signal.Good)))) ->
          Some(Source.App))
      )
    },
    test("subscribers that fall behind receive the latest event per light") {
      for
        devices <- Devices.make
        stream <- devices.subscribe
        _ <- pilot(first, 1L, dimming = Some(10)).flatMap(devices.merge(firstIp, _))
        _ <- pilot(second, 1L).flatMap(devices.merge(secondIp, _))
        _ <- pilot(first, 2L, dimming = Some(20)).flatMap(devices.merge(firstIp, _))
        events <- stream.take(2).runCollect
      yield assertTrue(
        events.map(_._1.macAddress) == Chunk(first, second),
        events.head._1.status.contains(Status.White(Temperature.Medium, brightness(20)))
      )
    },
    test("subscribers stop receiving events when their scope closes") {
      for
        devices <- Devices.make
        _ <- ZIO.scoped(devices.subscribe.unit)
        _ <- pilot(first, 1L).flatMap(devices.merge(firstIp, _))
        stream <- devices.subscribe
        events <- stream.take(1).runCollect
      yield assertTrue(events.map(_._1.macAddress) == Chunk(first))
    },
    test("touch, clearAuthoritative and reset only change known devices") {
      for
        devices <- Devices.make
        _ <- devices.merge(firstIp, Changes.Registered(first, 5L, Some(LocalIp)))
        _ <- pilot(first, 6L, pushed = true).flatMap(devices.merge(firstIp, _))
        _ <- devices.merge(firstIp, Changes.Updates(first, 7L, Update.Enabled(true), 100L))
        _ <- devices.touch(first, 3L)
        touchedEarlier <- devices.snapshot.map(_(first).lastSeen)
        _ <- devices.touch(first, 9L)
        touched <- devices.snapshot.map(_(first).lastSeen)
        _ <- devices.clearAuthoritative(first)
        cleared <- devices.snapshot.map(_(first).authoritativeUntil)
        _ <- devices.merge(firstIp, Changes.Updates(first, 8L, Update.Enabled(true), 100L))
        _ <- devices.reset(first)
        reset <- devices.snapshot.map(_(first))
        _ <- devices.touch(second, 10L)
        _ <- devices.touch(mac("aabbccddee03"), 10L)
        _ <- devices.clearAuthoritative(second)
        _ <- devices.reset(second)
        untouched <- devices.snapshot.map(_.keySet)
        lastSeenNone <- Devices.make.flatMap { fresh =>
          fresh.merge(firstIp, Changes.Updates(first, 1L, Update.Enabled(true))) *>
            fresh.touch(first, 4L) *> fresh.snapshot.map(_(first).lastSeen)
        }
      yield assertTrue(
        touchedEarlier.contains(6L),
        touched.contains(9L),
        cleared.isEmpty,
        reset.registration.isEmpty,
        reset.registeredIp.isEmpty,
        reset.registeredLocalIp.isEmpty,
        reset.pushedAt.isEmpty,
        reset.authoritativeUntil.isEmpty,
        untouched == Set(first),
        lastSeenNone.contains(4L)
      )
    },
    test("disconnect marks a device unreachable") {
      for
        devices <- Devices.make
        stream <- devices.subscribe
        _ <- pilot(first, 1L).flatMap(devices.merge(firstIp, _))
        _ <- settings(second, 1L).flatMap(devices.merge(secondIp, _))
        _ <- devices.disconnect(first)
        _ <- devices.disconnect(second)
        _ <- devices.disconnect(mac("aabbccddee03"))
        events <- stream.take(2).runCollect
        snapshot <- devices.snapshot
      yield assertTrue(
        events.map(_._1.macAddress) == Chunk(first, second),
        events.head._1.status.isEmpty,
        snapshot(first).state.isEmpty,
        snapshot.keySet == Set(first, second)
      )
    },
    test("disconnectInactive marks devices that have been silent since the cutoff unreachable") {
      for
        devices <- Devices.make
        _ <- pilot(first, 1L).flatMap(devices.merge(firstIp, _))
        _ <- pilot(second, 10L).flatMap(devices.merge(secondIp, _))
        _ <- devices.merge(ip("192.168.1.33"), Changes.Updates(mac("aabbccddee03"), 1L, Update.Enabled(true)))
        _ <- devices.disconnectInactive(5L)
        snapshot <- devices.snapshot
      yield assertTrue(
        snapshot(first).state.isEmpty,
        snapshot(second).state.contains(true),
        snapshot(mac("aabbccddee03")).state.contains(true)
      )
    },
    test("purge forgets devices that have been silent since the cutoff") {
      for
        devices <- Devices.make
        _ <- pilot(first, 1L).flatMap(devices.merge(firstIp, _))
        _ <- pilot(second, 10L).flatMap(devices.merge(secondIp, _))
        _ <- devices.merge(ip("192.168.1.33"), Changes.Updates(mac("aabbccddee03"), 1L, Update.Enabled(true)))
        stream <- devices.subscribe
        _ <- stream.take(3).runCollect
        removed <- devices.purge(10L)
        events <- stream.take(2).runCollect
        snapshot <- devices.snapshot
      yield assertTrue(
        removed.toSet == Set(first, mac("aabbccddee03")),
        events.toSet == Set(Light(first, None, None) -> None, Light(mac("aabbccddee03"), None, None) -> None),
        snapshot.keySet == Set(second)
      )
    }
  )
