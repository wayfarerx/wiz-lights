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

import zio.{Chunk, Duration, LogLevel, Scope, UIO, URIO, ZIO}
import zio.test.*

import network.*
import protocol.*

import DispatcherSpec.{a, b, c, ipA, ipB, ipC, Fixture}
import RecordingNetwork.*

/**
 * Specifications for the housekeeper.
 *
 * Unless a test says otherwise, discovery runs every second, reachable devices are probed after a minute of silence,
 * devices are marked unreachable after 2.5 seconds of silence, purges run every three seconds, silent devices are
 * forgotten after ten seconds, settings are read again after five seconds, topology changes settle for 100 ms, and the
 * start-up announcement is not repeated.
 */
object HousekeeperSpec extends ZIOSpecDefault:

  /** The IP address of a device that broadcasts do not reach. */
  val remote: InetAddress = ip("10.0.0.50")

  /**
   * Creates a dispatcher fixture with a local host for the first device, and a housekeeper over it.
   *
   * @param knownDevices      The IP addresses of devices that broadcasts do not reach.
   * @param discoveryInterval The time between discovery attempts, in milliseconds.
   * @param silenceTimeout    The time without hearing from a reachable device after which it is probed, in milliseconds.
   * @param announceBackoffs  The times to wait between repeating the start-up announcement, in milliseconds.
   * @return The dispatcher fixture and the housekeeper.
   */
  def housekeeper(
    knownDevices: Set[InetAddress] = Set(remote),
    discoveryInterval: Long = 1000L,
    silenceTimeout: Long = 60000L,
    announceBackoffs: List[Long] = Nil
  ): URIO[Scope, (Fixture, Housekeeper)] = for
    f <- DispatcherSpec.fixture()
    clock <- ZIO.clock
    _ <- f.network.localhosts.set(Map(ipA -> (LocalMac, LocalIp)))
    registrar = Registrar(
      Duration.fromMillis(300000L),
      Duration.fromMillis(60000L),
      0.45,
      f.store,
      f.dispatcher,
      f.network,
      clock
    )
    housekeeper <- Housekeeper.make(
      Duration.fromMillis(discoveryInterval),
      Duration.fromMillis(silenceTimeout),
      Duration.fromMillis(10000L),
      Duration.fromMillis(5000L),
      2.5,
      3.0,
      Duration.fromMillis(100L),
      announceBackoffs.map(Duration.fromMillis),
      knownDevices,
      f.store,
      f.dispatcher,
      registrar,
      f.network,
      clock
    )
  yield f -> housekeeper

  /** Returns the messages logged at error level so far. */
  val errors: UIO[Chunk[String]] = ZTestLogger.logOutput.map(_.filter(_.logLevel == LogLevel.Error).map(_.message()))

  override def spec: Spec[TestEnvironment & Scope, Any] = suite("HousekeeperSpec")(
    test("run announces this controller to every device it can reach") {
      for
        (f, housekeeper) <- housekeeper()
        _ <- housekeeper.run
        _ <- settle
        published <- f.network.published.get
      yield assertTrue(
        published == Chunk(
          Outgoing.Broadcast(GetPilotRequest()),
          Outgoing.Broadcast(GetSystemConfigRequest()),
          Outgoing.Send(Set(remote), GetPilotRequest()),
          Outgoing.Send(Set(remote), GetSystemConfigRequest())
        )
      )
    },
    test("run repeats the announcement after each announce backoff") {
      val announcement = Chunk(Outgoing.Broadcast(GetPilotRequest()), Outgoing.Broadcast(GetSystemConfigRequest()))
      for
        (f, housekeeper) <- housekeeper(Set.empty, discoveryInterval = 60000L, announceBackoffs = List(100L, 200L))
        _ <- housekeeper.run
        _ <- settle
        initial <- f.network.drain
        _ <- advance(99L)
        early <- f.network.drain
        _ <- advance(1L)
        first <- f.network.drain
        _ <- advance(200L)
        second <- f.network.drain
        _ <- advance(10000L)
        after <- f.network.drain
      yield assertTrue(
        initial == announcement,
        early.isEmpty,
        first == announcement,
        second == announcement,
        after.isEmpty
      )
    },
    test("reannounce announces again and replaces the pending repetitions") {
      val announcement = Chunk(Outgoing.Broadcast(GetPilotRequest()), Outgoing.Broadcast(GetSystemConfigRequest()))
      for
        (f, housekeeper) <- housekeeper(Set.empty, discoveryInterval = 60000L, announceBackoffs = List(100L, 200L))
        _ <- housekeeper.run
        _ <- settle
        _ <- advance(150L)
        _ <- f.network.drain
        _ <- housekeeper.reannounce *> settle
        immediate <- f.network.drain
        _ <- advance(100L)
        first <- f.network.drain
        _ <- advance(200L)
        second <- f.network.drain
        _ <- advance(10000L)
        after <- f.network.drain
      yield assertTrue(
        immediate == announcement,
        first == announcement,
        second == announcement,
        after.isEmpty
      )
    },
    test("run only broadcasts when there are no known devices") {
      for
        (f, housekeeper) <- housekeeper(Set.empty)
        _ <- housekeeper.run
        _ <- advance(1000L)
        published <- f.network.published.get
      yield assertTrue(published.forall(_.isInstanceOf[Outgoing.Broadcast]), published.size == 3)
    },
    test("discovery probes silent devices and marks devices that stay silent unreachable") {
      for
        (f, housekeeper) <- housekeeper()
        _ <- f.known(a, ipA)
        _ <- f.known(b, ipB)
        _ <- f.store.merge(ipB, Changes.Registered(b, 0L, Some(LocalIp)))
        _ <- housekeeper.run
        _ <- settle
        _ <- f.network.drain
        _ <- advance(500L)
        _ <- f.store.touch(b, 500L)
        _ <- advance(500L)
        probesA <- f.getPilots(ipA)
        probesB <- f.getPilots(ipB)
        discovery <- f.network.published.get
        _ <- advance(2000L)
        stateA <- f.state(a)
        stateB <- f.state(b)
      yield assertTrue(
        probesA.size == 1,
        probesB.isEmpty,
        discovery.contains(Outgoing.Broadcast(GetPilotRequest())),
        discovery.contains(Outgoing.Send(Set(remote), GetPilotRequest())),
        stateA.state.isEmpty,
        stateB.state.contains(true)
      )
    },
    test("watch probes reachable devices that go silent and marks them unreachable if the probe goes unanswered") {
      for
        (f, housekeeper) <- housekeeper(Set.empty, discoveryInterval = 60000L, silenceTimeout = 400L)
        _ <- f.known(a, ipA)
        _ <- f.known(b, ipB)
        _ <- f.known(c, ipC, None)
        _ <- housekeeper.run
        _ <- settle
        _ <- f.network.drain
        heartbeat = (from: Int, to: Int) =>
          ZIO.foreachDiscard(from to to)(step => advance(100L) *> f.store.touch(b, step * 100L))
        _ <- heartbeat(1, 3)
        quiet <- f.getPilots(ipA)
        _ <- heartbeat(4, 6)
        probed <- f.getPilots(ipA)
        probedState <- f.state(a)
        _ <- heartbeat(7, 16)
        stateA <- f.state(a)
        stateB <- f.state(b)
        probesA <- f.getPilots(ipA)
        _ <- heartbeat(17, 30)
        laterA <- f.getPilots(ipA)
        probesB <- f.getPilots(ipB)
        probesC <- f.getPilots(ipC)
      yield assertTrue(
        quiet.isEmpty,
        probed.nonEmpty,
        probedState.state.contains(true),
        stateA.state.isEmpty,
        stateB.state.contains(true),
        laterA.size == probesA.size,
        probesB.isEmpty,
        probesC.isEmpty
      )
    },
    test("purges forget silent devices and read stale settings") {
      for
        (f, housekeeper) <- housekeeper()
        _ <- f.known(a, ipA)
        _ <- f.known(b, ipB)
        _ <- f.store.merge(ipC, Changes.Updates(c, 0L, model.Update.Enabled(true)))
        _ <- housekeeper.run
        _ <- advance(6005L)
        settings <- f.network.sentTo(ipB).map(_.collect { case request: GetSystemConfigRequest => request })
        _ <- f.store.touch(b, 6000L) *> advance(6000L)
        devices <- f.store.snapshot
      yield assertTrue(settings.nonEmpty, devices.keySet == Set(b))
    },
    test("topology changes force registration and discovery once they settle") {
      for
        (f, housekeeper) <- housekeeper()
        _ <- f.known(a, ipA)
        _ <- housekeeper.run
        _ <- settle
        _ <- f.network.drain
        _ <- f.network.emit(Event.Activated(LocalMac, ip(LocalIp), 24))
        _ <- settle
        _ <- f.network.emit(Event.Deactivated(LocalMac, ip(LocalIp), 24))
        _ <- advance(100L)
        published <- f.network.published.get
        registrations = published.collect { case Outgoing.Send(_, request: RegistrationRequest) => request }
      yield assertTrue(registrations.size == 1, published.count(_ == Outgoing.Broadcast(GetPilotRequest())) == 1)
    },
    test("a defect in one run of background work does not stop later runs") {
      for
        (f, housekeeper) <- housekeeper(Set.empty)
        _ <- housekeeper.run
        _ <- settle
        _ <- f.network.failing.set(true)
        _ <- f.network.emit(Event.Activated(LocalMac, ip(LocalIp), 24))
        _ <- advance(1000L)
        _ <- f.network.failing.set(false)
        _ <- f.network.drain
        _ <- advance(1000L)
        published <- f.network.published.get
        logs <- errors
      yield assertTrue(
        published == Chunk(Outgoing.Broadcast(GetPilotRequest())),
        logs.contains("Unable to complete topology change."),
        logs.contains("Unable to complete discovery.")
      )
    }
  )
