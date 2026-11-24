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

import zio.{Clock, Duration, Schedule, Scope, UIO, URIO, ZIO}

import network.*
import protocol.*

/**
 * Runs the background work that keeps the known devices current.
 *
 *  - `announce` once, at start-up.
 *  - `discover` every discovery interval.
 *  - Registration refresh every half registration lifetime.
 *  - `purge` every discovery interval × π.
 *  - Forced registration and `discover` whenever the local network topology changes.
 *
 * @param discoveryInterval The time between discovery attempts.
 * @param purgeTimeout      The time after which a silent device is forgotten.
 * @param settingsMaxAge    The age after which device settings are read again.
 * @param knownDevices      The IP addresses of devices that broadcasts do not reach.
 * @param store             The known devices.
 * @param dispatcher        The dispatcher that sends requests to devices.
 * @param registrar         The registrar that keeps this controller registered with devices.
 * @param network           The network service.
 * @param clock             The clock service.
 */
private final class Housekeeper(
  discoveryInterval: Duration,
  purgeTimeout: Duration,
  settingsMaxAge: Duration,
  knownDevices: Set[InetAddress],
  store: Devices,
  dispatcher: Dispatcher,
  registrar: Registrar,
  network: Network,
  clock: Clock
):

  import Housekeeper.*

  /** The time after which a silent device is marked unreachable. */
  private val inactiveAfterMillis: Long = (discoveryInterval.toMillis * InactivityFactor).toLong

  /** The time between purges, chosen so purges do not line up with discovery attempts. */
  private val purgeInterval: Duration = Duration.fromNanos((discoveryInterval.toNanos * PurgeFactor).toLong)

  /** Starts all background work, which stops when the scope closes. */
  def run: URIO[Scope, Unit] = for
    _ <- network.events
      .debounce(TopologyDebounce)
      .mapZIO(_ => registrar.forceAll *> discover)
      .runDrain
      .forkScoped
    _ <- announce
    _ <- discover.repeat(Schedule.fixed(discoveryInterval)).delay(discoveryInterval).forkScoped
    _ <- registrar.refreshAll.repeat(Schedule.fixed(registrar.refreshInterval)).forkScoped
    _ <- purge.repeat(Schedule.fixed(purgeInterval)).forkScoped
  yield ()

  /** Asks every reachable device for its state and settings. */
  private def announce: UIO[Unit] = for
    _ <- network.publish(Outgoing.Broadcast(GetPilotRequest()))
    _ <- network.publish(Outgoing.Broadcast(GetSystemConfigRequest()))
    _ <- ZIO.when(knownDevices.nonEmpty) {
      network.publish(Outgoing.Send(knownDevices, GetPilotRequest())) *>
        network.publish(Outgoing.Send(knownDevices, GetSystemConfigRequest()))
    }
  yield ()

  /**
   * Finds new devices with a broadcast, probes known devices that have been silent for a discovery interval, and
   * marks devices that have been silent for too long unreachable.
   */
  private def discover: UIO[Unit] = for
    now <- clock.millis
    _ <- network.publish(Outgoing.Broadcast(GetPilotRequest()))
    devices <- store.snapshot
    silent = devices.values.collect {
      case state if state.inetAddress.isDefined && state.lastSeen.forall(_ <= now - discoveryInterval.toMillis) =>
        state.macAddress
    }
    _ <- dispatcher.send(silent, GetPilotRequest())
    _ <- ZIO.when(knownDevices.nonEmpty)(network.publish(Outgoing.Send(knownDevices, GetPilotRequest())))
    _ <- store.disconnectInactive(now - inactiveAfterMillis)
  yield ()

  /**
   * Marks devices that have been silent for too long unreachable, forgets devices that have been silent past the
   * purge timeout, abandons stale requests, and reads settings that have gone stale.
   */
  private def purge: UIO[Unit] = for
    now <- clock.millis
    _ <- store.disconnectInactive(now - inactiveAfterMillis)
    removed <- store.purge(now - purgeTimeout.toMillis)
    _ <- ZIO.foreachDiscard(removed)(dispatcher.forget)
    _ <- dispatcher.expireStale(now)
    devices <- store.snapshot
    staleSettings = devices.values.collect {
      case state if state.inetAddress.isDefined && state.settingsStale(now, settingsMaxAge.toMillis) => state.macAddress
    }
    _ <- dispatcher.send(staleSettings, GetSystemConfigRequest())
  yield ()

/**
 * Constants for housekeepers.
 */
private object Housekeeper:

  /** The number of discovery intervals a device may be silent for before it is marked unreachable. */
  private val InactivityFactor: Double = 2.5

  /** The number of discovery intervals between purges. */
  private val PurgeFactor: Double = Math.PI

  /** The time to wait for the local network topology to settle before reacting to it. */
  private val TopologyDebounce: Duration = Duration.fromMillis(500L)
