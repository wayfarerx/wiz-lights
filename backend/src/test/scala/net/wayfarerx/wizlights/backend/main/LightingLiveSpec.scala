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

import zio.{Chunk, Clock, Scope, UIO, URIO, ZIO, ZLayer}
import zio.test.*

import model.*
import network.*
import protocol.*
import service.*

import RecordingNetwork.*

/**
 * Specifications for the live lighting service, which runs with the default configuration.
 */
object LightingLiveSpec extends ZIOSpecDefault:

  /** Returns the MAC address of the device with the specified index. */
  def device(index: Int): MacAddress = mac(f"aabbccdd01$index%02x")

  /** Returns the IP address of the device with the specified index. */
  def address(index: Int): InetAddress = ip(s"192.168.1.${100 + index}")

  /**
   * Creates a live lighting service over a recording network.
   *
   * @return The lighting service and its network.
   */
  def lighting: URIO[Scope, (Lighting, RecordingNetwork)] = for
    network <- RecordingNetwork.make
    configuration <- Configuration.make().orDie
    clock <- ZIO.clock
    lighting <- LightingLive.make(configuration, clock, network)
  yield lighting -> network

  /** Makes the devices with the specified indexes known by having them report their state. */
  def report(network: RecordingNetwork, indexes: Range): UIO[Unit] =
    ZIO.foreachDiscard(indexes) { index =>
      network.receive(address(index), GetPilotResponse(Right(GetPilotResponsePayload(device(index), -50, state = true))))
    } *> settle

  override def spec: Spec[TestEnvironment & Scope, Any] = suite("LightingLiveSpec")(
    test("queries answer from the known devices") {
      for
        (lighting, network) <- lighting
        _ <- report(network, 0 until 1)
        lights <- lighting.lights
        known <- lighting.get(device(0))
        unknown <- lighting.get(device(1))
        some <- lighting.getAll(List(device(0), device(1)))
      yield
        val expected = Light(device(0), Some(Status.White(Temperature.Medium, Brightness.Brightest)),
          Some(Info(ipAddress("192.168.1.100"), Some(Signal.Good))))
        assertTrue(
          lights == Set(expected),
          known == expected,
          unknown == Light(device(1), None, None),
          some == Map(device(0) -> expected)
        )
    },
    test("every update is sent to its devices") {
      val red = color(255, 0, 0)
      val on = SetPilotRequest(state = Some(true))
      for
        (lighting, network) <- lighting
        _ <- report(network, 0 until 18)
        _ <- network.drain
        _ <- lighting.update(device(0), true)
        _ <- lighting.updateAll(List(device(1)), true)
        _ <- lighting.update(device(2), brightness(50))
        _ <- lighting.updateAll(List(device(3)), brightness(50))
        _ <- lighting.update(device(4), temperature(3000))
        _ <- lighting.updateAll(List(device(5)), temperature(3000))
        _ <- lighting.update(device(6), red)
        _ <- lighting.updateAll(List(device(7)), red)
        _ <- lighting.update(device(8), Scene.Static.Cozy: Scene)
        _ <- lighting.updateAll(List(device(9)), Scene.Static.Cozy: Scene)
        _ <- lighting.update(device(10), Scene.Dynamic.Ocean, speed(30))
        _ <- lighting.updateAll(List(device(11)), Scene.Dynamic.Ocean, speed(30))
        _ <- lighting.update(device(12), speed(40))
        _ <- lighting.updateAll(List(device(13)), speed(40))
        _ <- lighting.update(device(14), Status.Disabled: Status)
        _ <- lighting.updateAll(List(device(15)), Status.Disabled: Status)
        _ <- lighting.update(device(16), Update.Enabled(false): Update)
        _ <- lighting.updateAll(List(device(17)), Update.Enabled(false): Update)
        _ <- settle
        sent <- ZIO.foreach((0 until 18).toList) { index =>
          network.sentTo(address(index)).map(_.collect { case request: SetPilotRequest => request.copy(id = None) })
        }
      yield assertTrue(
        sent.map(_.toList) == List(
          on, on,
          on.copy(dimming = Some(50)), on.copy(dimming = Some(50)),
          on.copy(temp = Some(3000)), on.copy(temp = Some(3000)),
          on.copy(r = Some(255), g = Some(0), b = Some(0), c = Some(0), w = Some(0)),
          on.copy(r = Some(255), g = Some(0), b = Some(0), c = Some(0), w = Some(0)),
          on.copy(sceneId = Some(6)), on.copy(sceneId = Some(6)),
          on.copy(sceneId = Some(1), speed = Some(30)), on.copy(sceneId = Some(1), speed = Some(30)),
          SetPilotRequest(speed = Some(40)), SetPilotRequest(speed = Some(40)),
          SetPilotRequest(state = Some(false)), SetPilotRequest(state = Some(false)),
          SetPilotRequest(state = Some(false)), SetPilotRequest(state = Some(false))
        ).map(List(_))
      )
    },
    test("subscribe streams the known lights") {
      for
        (lighting, network) <- lighting
        _ <- report(network, 0 until 2)
        stream <- lighting.subscribe
        lights <- stream.take(2).runCollect
      yield assertTrue(lights.map(_._1.macAddress).toList == List(device(0), device(1)))
    },
    test("refresh announces this controller again") {
      for
        (lighting, network) <- lighting
        _ <- settle
        _ <- network.drain
        _ <- lighting.refresh *> settle
        published <- network.published.get
      yield assertTrue(
        published.take(2) == Chunk(Outgoing.Broadcast(GetPilotRequest()), Outgoing.Broadcast(GetSystemConfigRequest()))
      )
    },
    test("closing the service deregisters from the registered devices") {
      for
        network <- RecordingNetwork.make
        _ <- network.localhosts.set(Map(address(0) -> (LocalMac, LocalIp)))
        _ <- ZIO.scoped {
          for
            configuration <- Configuration.make().orDie
            clock <- ZIO.clock
            _ <- LightingLive.make(configuration, clock, network)
            _ <- report(network, 0 until 1)
            _ <- network.receive(address(0), RegistrationResponse(Right(RegistrationResponsePayload(true)))) *> settle
            _ <- network.drain
          yield ()
        }
        published <- network.published.get
      yield assertTrue(
        published.contains(Outgoing.Send(Set(address(0)), RegistrationRequest(LocalMac, LocalIp, register = false)))
      )
    },
    test("layer provides the live lighting service") {
      for
        network <- RecordingNetwork.make
        configuration <- Configuration.make().orDie
        clock <- ZIO.clock
        lights <- ZIO.serviceWithZIO[Lighting](_.lights).provide(
          ZLayer.succeed(configuration),
          ZLayer.succeed[Clock](clock),
          ZLayer.succeed[Network](network),
          LightingLive.layer
        )
      yield assertTrue(lights.isEmpty)
    }
  )
