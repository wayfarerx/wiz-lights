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

import zio.{Clock, Duration, Fiber, Ref, Schedule, Scope, UIO, URIO, ZIO}

import network.*
import protocol.*

/**
 * Runs the background work that keeps the known devices current.
 *
 *  - `announce` at start-up, and again after each of the announce backoffs, because devices on Wi-Fi often miss a
 *    single broadcast. `reannounce` does the same again on request, replacing any repetitions still pending.
 *  - `discover` every discovery interval.
 *  - `watch` every quarter of the silence timeout.
 *  - Registration refresh every half registration lifetime or half push timeout, whichever is shorter.
 *  - `purge` every discovery interval × π.
 *  - Forced registration and `discover` whenever the local network topology changes.
 *
 * @param discoveryInterval The time between discovery attempts.
 * @param silenceTimeout    The time without hearing from a reachable device after which it is probed.
 * @param purgeTimeout      The time after which a silent device is forgotten.
 * @param settingsMaxAge    The age after which device settings are read again.
 * @param inactivityFactor  The number of discovery intervals a silent device has before it is marked unreachable.
 * @param purgeFactor       The number of discovery intervals between purges.
 * @param topologyDebounce  The time to wait for the local network topology to settle before reacting to it.
 * @param announceBackoffs  The durations to wait between repeating the start-up announcement.
 * @param knownDevices      The IP addresses of devices that broadcasts do not reach.
 * @param store             The known devices.
 * @param dispatcher        The dispatcher that sends requests to devices.
 * @param registrar         The registrar that keeps this controller registered with devices.
 * @param network           The network service.
 * @param clock             The clock service.
 * @param scope             The scope repeated announcements run in.
 * @param repeating         The fiber that repeats the latest announcement, if any.
 */
private final class Housekeeper private (
  discoveryInterval: Duration,
  silenceTimeout: Duration,
  purgeTimeout: Duration,
  settingsMaxAge: Duration,
  inactivityFactor: Double,
  purgeFactor: Double,
  topologyDebounce: Duration,
  announceBackoffs: List[Duration],
  knownDevices: Set[InetAddress],
  store: Devices,
  dispatcher: Dispatcher,
  registrar: Registrar,
  network: Network,
  clock: Clock,
  scope: Scope,
  repeating: Ref.Synchronized[Option[Fiber[Nothing, Unit]]]
):

  /** The time after which a silent device is marked unreachable. */
  private val inactiveAfterMillis: Long = (discoveryInterval.toMillis * inactivityFactor).toLong

  /** The time between checks for reachable devices that have gone silent. */
  private val watchInterval: Duration = silenceTimeout.dividedBy(4)

  /** The time between purges, chosen so purges do not line up with discovery attempts. */
  private val purgeInterval: Duration = Duration.fromNanos((discoveryInterval.toNanos * purgeFactor).toLong)

  /** Starts all background work, which stops when the scope closes. */
  def run: URIO[Scope, Unit] = for
    _ <- network.events
      .debounce(topologyDebounce)
      .mapZIO(_ => logged("topology change")(registrar.forceAll *> discover))
      .runDrain
      .forkScoped
    _ <- reannounce
    _ <- logged("discovery")(discover).repeat(Schedule.fixed(discoveryInterval)).delay(discoveryInterval).forkScoped
    _ <- logged("watch")(watch).repeat(Schedule.fixed(watchInterval)).delay(watchInterval).forkScoped
    _ <- logged("registration")(registrar.refreshAll).repeat(Schedule.fixed(registrar.refreshInterval)).forkScoped
    _ <- logged("purge")(purge).repeat(Schedule.fixed(purgeInterval)).forkScoped
  yield ()

  /**
   * Announces this controller to every device now, then repeats the announcement after each of the announce backoffs in
   * the background, as at start-up. Any repetitions of an earlier announcement that are still pending are cancelled.
   */
  def reannounce: UIO[Unit] =
    repeating.updateZIO: previous =>
      ZIO.foreachDiscard(previous)(_.interrupt) *> announce *> repeat.forkIn(scope).asSome

  /** Repeats the announcement after each of the announce backoffs. */
  private def repeat: UIO[Unit] =
    ZIO.foreachDiscard(announceBackoffs)(backoff => logged("announcement")(announce).delay(backoff))

  /**
   * Logs a defect in one run of background work, so it does not stop the runs that follow.
   *
   * @param kind   The kind of background work, for logging.
   * @param effect The background work.
   */
  private def logged(kind: String)(effect: UIO[Unit]): UIO[Unit] =
    effect.catchAllCause(ZIO.logErrorCause(s"Unable to complete $kind.", _))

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
    _ <- dispatcher.ensure(silent, GetPilotRequest())
    _ <- ZIO.when(knownDevices.nonEmpty)(network.publish(Outgoing.Send(knownDevices, GetPilotRequest())))
    _ <- store.disconnectInactive(now - inactiveAfterMillis)
  yield ()

  /**
   * Probes reachable devices that haven't been heard from for the silence timeout. Registered devices push a heartbeat
   * every few seconds, so one that falls silent has probably lost power. An unanswered probe marks it unreachable.
   */
  private def watch: UIO[Unit] = for
    now <- clock.millis
    devices <- store.snapshot
    silent = devices.values.collect {
      case state if state.state.isDefined && state.inetAddress.isDefined &&
        state.lastSeen.forall(_ <= now - silenceTimeout.toMillis) => state.macAddress
    }
    _ <- dispatcher.ensure(silent, GetPilotRequest()).when(silent.nonEmpty)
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
    _ <- dispatcher.ensure(staleSettings, GetSystemConfigRequest())
  yield ()

/**
 * Factory for housekeepers.
 */
private object Housekeeper:

  /**
   * Creates a housekeeper whose repeated announcements run until the scope closes.
   *
   * @param discoveryInterval The time between discovery attempts.
   * @param silenceTimeout    The time without hearing from a reachable device after which it is probed.
   * @param purgeTimeout      The time after which a silent device is forgotten.
   * @param settingsMaxAge    The age after which device settings are read again.
   * @param inactivityFactor  The number of discovery intervals a silent device has before it is marked unreachable.
   * @param purgeFactor       The number of discovery intervals between purges.
   * @param topologyDebounce  The time to wait for the local network topology to settle before reacting to it.
   * @param announceBackoffs  The durations to wait between repeating the start-up announcement.
   * @param knownDevices      The IP addresses of devices that broadcasts do not reach.
   * @param store             The known devices.
   * @param dispatcher        The dispatcher that sends requests to devices.
   * @param registrar         The registrar that keeps this controller registered with devices.
   * @param network           The network service.
   * @param clock             The clock service.
   * @return A housekeeper.
   */
  def make(
    discoveryInterval: Duration,
    silenceTimeout: Duration,
    purgeTimeout: Duration,
    settingsMaxAge: Duration,
    inactivityFactor: Double,
    purgeFactor: Double,
    topologyDebounce: Duration,
    announceBackoffs: List[Duration],
    knownDevices: Set[InetAddress],
    store: Devices,
    dispatcher: Dispatcher,
    registrar: Registrar,
    network: Network,
    clock: Clock
  ): URIO[Scope, Housekeeper] = for
    scope <- ZIO.scope
    repeating <- Ref.Synchronized.make(Option.empty[Fiber[Nothing, Unit]])
  yield Housekeeper(
    discoveryInterval,
    silenceTimeout,
    purgeTimeout,
    settingsMaxAge,
    inactivityFactor,
    purgeFactor,
    topologyDebounce,
    announceBackoffs,
    knownDevices,
    store,
    dispatcher,
    registrar,
    network,
    clock,
    scope,
    repeating
  )
