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

import scala.annotation.targetName

import zio.{Clock, Duration, Scope, UIO, URIO, URLayer, ZIO, ZLayer}
import zio.stream.UStream

import model.*
import network.*
import service.*

/**
 * The live implementation of the lighting service.
 *
 * This class only answers queries and accepts updates. Its collaborators do the work, and [[LightingLive.make]]
 * wires them together:
 *
 *  - [[Devices]] holds the known devices and publishes light events when they change.
 *  - [[Dispatcher]] sends requests to devices, retrying them until they are answered.
 *  - [[Registrar]] keeps this controller registered with devices, so they push their changes to it.
 *  - [[Receiver]] handles the responses devices send back.
 *  - [[Housekeeper]] runs discovery, registration refresh and purging in the background.
 *
 * @param store      The known devices.
 * @param dispatcher The dispatcher that sends updates to devices.
 * @param announce   Announces this controller to every device again, as the [[Housekeeper]] does at start-up.
 */
final class LightingLive private(store: Devices, dispatcher: Dispatcher, announce: UIO[Unit]) extends Lighting:

  /* Return the lights managed by this service. */
  override def lights: UIO[Set[Light]] =
    store.snapshot.map(_.values.map(_.toLight).toSet)

  /* Return the light with the specified MAC address. */
  override def get(macAddress: MacAddress): UIO[Light] =
    store.snapshot.map(_.get(macAddress).fold(Light(macAddress, None, None))(_.toLight))

  /* Return the lights with the specified MAC addresses. */
  override def getAll(macAddresses: Iterable[MacAddress]): UIO[Map[MacAddress, Light]] =
    store.snapshot.map { devices =>
      macAddresses.flatMap(macAddress => devices.get(macAddress).map(macAddress -> _.toLight)).toMap
    }

  /* Update the enabled state of the light at the specified MAC address. */
  override def update(macAddress: MacAddress, enabled: Boolean): UIO[Unit] =
    updateAll(List(macAddress), enabled)

  /* Update the enabled state of the lights at the specified MAC addresses. */
  override def updateAll(macAddresses: Iterable[MacAddress], enabled: Boolean): UIO[Unit] =
    updateAll(macAddresses, Update.Enabled(enabled))

  /* Update the brightness of the light at the specified MAC address. */
  @targetName("updateBrightness")
  override def update(macAddress: MacAddress, brightness: Brightness): UIO[Unit] =
    updateAll(List(macAddress), brightness)

  /* Update the brightness of the lights at the specified MAC addresses. */
  @targetName("updateAllBrightness")
  override def updateAll(macAddresses: Iterable[MacAddress], brightness: Brightness): UIO[Unit] =
    updateAll(macAddresses, Update.Brightness(brightness))

  /* Update the color temperature of the light at the specified MAC address. */
  @targetName("updateTemperature")
  override def update(macAddress: MacAddress, temperature: Temperature): UIO[Unit] =
    updateAll(List(macAddress), temperature)

  /* Update the color temperature of the lights at the specified MAC addresses. */
  @targetName("updateAllTemperature")
  override def updateAll(macAddresses: Iterable[MacAddress], temperature: Temperature): UIO[Unit] =
    updateAll(macAddresses, Update.Temperature(temperature))

  /* Update the color of the light at the specified MAC address. */
  override def update(macAddress: MacAddress, color: Color): UIO[Unit] =
    updateAll(List(macAddress), color)

  /* Update the color of the lights at the specified MAC addresses. */
  override def updateAll(macAddresses: Iterable[MacAddress], color: Color): UIO[Unit] =
    updateAll(macAddresses, Update.Color(color))

  /* Update the scene of the light at the specified MAC address. */
  override def update(macAddress: MacAddress, scene: Scene): UIO[Unit] =
    updateAll(List(macAddress), scene)

  /* Update the scene of the lights at the specified MAC addresses. */
  override def updateAll(macAddresses: Iterable[MacAddress], scene: Scene): UIO[Unit] =
    updateAll(macAddresses, Update.Scene(scene))

  /* Update the dynamic scene and speed of the light at the specified MAC address. */
  override def update(macAddress: MacAddress, scene: Scene.Dynamic, speed: Speed): UIO[Unit] =
    updateAll(List(macAddress), scene, speed)

  /* Update the dynamic scene and speed of the lights at the specified MAC addresses. */
  override def updateAll(macAddresses: Iterable[MacAddress], scene: Scene.Dynamic, speed: Speed): UIO[Unit] =
    updateAll(macAddresses, Update.Dynamic(scene, speed))

  /* Update the dynamic scene speed of the light at the specified MAC address. */
  @targetName("updateSpeed")
  override def update(macAddress: MacAddress, speed: Speed): UIO[Unit] =
    updateAll(List(macAddress), speed)

  /* Update the dynamic scene speed of the lights at the specified MAC addresses. */
  @targetName("updateAllSpeed")
  override def updateAll(macAddresses: Iterable[MacAddress], speed: Speed): UIO[Unit] =
    updateAll(macAddresses, Update.Speed(speed))

  /* Update the status of the light at the specified MAC address. */
  override def update(macAddress: MacAddress, status: Status): UIO[Unit] =
    updateAll(List(macAddress), status)

  /* Update the statuses of the lights at the specified MAC addresses. */
  override def updateAll(macAddresses: Iterable[MacAddress], status: Status): UIO[Unit] =
    updateAll(macAddresses, Update.Status(status))

  /* Update the light at the specified MAC address using the specified update. */
  override def update(macAddress: MacAddress, update: Update): UIO[Unit] =
    updateAll(List(macAddress), update)

  /* Update the lights at the specified MAC addresses using the specified update. */
  override def updateAll(macAddresses: Iterable[MacAddress], update: Update): UIO[Unit] =
    dispatcher.sendUpdate(macAddresses, update)

  /* Subscribe to events from this service. */
  override def subscribe: URIO[Scope, UStream[(Light, Option[Source])]] =
    store.subscribe

  /* Announce this controller to every device again. */
  override def refresh: UIO[Unit] =
    announce

/**
 * Factory for live lighting services.
 */
object LightingLive:

  /** The layer that provides the live lighting service. */
  val layer: URLayer[Configuration & Clock & Network, Lighting] = ZLayer.scoped {
    for
      configuration <- ZIO.service[Configuration]
      clock <- ZIO.service[Clock]
      network <- ZIO.service[Network]
      service <- make(configuration, clock, network)
    yield service
  }

  /**
   * Creates a live lighting service whose background work runs until the scope closes. When it does, this controller
   * deregisters from the devices, after the background work has stopped so nothing registers again.
   *
   * @param configuration The configuration to use.
   * @param clock         The clock service.
   * @param network       The network service.
   * @return A live lighting service.
   */
  def make(configuration: Configuration, clock: Clock, network: Network): URIO[Scope, Lighting] = for
    store <- Devices.make
    dispatcher <- Dispatcher.make(
      Duration.fromScala(configuration.coalesceWindow),
      Duration.fromScala(configuration.burstPacing),
      Duration.fromScala(configuration.invocationTimeout),
      Duration.fromScala(configuration.guardHeadroom),
      Duration.fromScala(configuration.responseTimeout),
      configuration.retryBackoffs.map(Duration.fromScala),
      store,
      network,
      clock
    )
    registrar = Registrar(
      Duration.fromScala(configuration.registrationTtl),
      Duration.fromScala(configuration.pushTimeout),
      configuration.renewalFraction,
      store,
      dispatcher,
      network,
      clock
    )
    _ <- ZIO.addFinalizer(registrar.deregisterAll)
    receiver = Receiver(Duration.fromScala(configuration.settingsMaxAge), store, dispatcher, registrar, network, clock)
    housekeeper <- Housekeeper.make(
      Duration.fromScala(configuration.discoveryInterval),
      Duration.fromScala(configuration.silenceTimeout),
      Duration.fromScala(configuration.purgeTimeout),
      Duration.fromScala(configuration.settingsMaxAge),
      configuration.inactivityFactor,
      configuration.purgeFactor,
      Duration.fromScala(configuration.topologyDebounce),
      configuration.announceBackoffs.map(Duration.fromScala),
      configuration.knownDevices,
      store,
      dispatcher,
      registrar,
      network,
      clock
    )
    _ <- receiver.run
    _ <- housekeeper.run
  yield LightingLive(store, dispatcher, housekeeper.reannounce)
