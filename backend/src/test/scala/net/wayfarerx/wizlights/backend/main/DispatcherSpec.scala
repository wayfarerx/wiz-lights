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

import zio.{Chunk, Duration, Scope, UIO, URIO, ZIO}
import zio.test.*

import model.*
import network.*
import protocol.*

import Dispatcher.Delivery
import RecordingNetwork.*

/**
 * Specifications for the dispatcher.
 *
 * Unless stated otherwise, the dispatcher coalesces updates for 50 ms, paces bursts by 5 ms, waits 200, 350 and 500 ms
 * after its three attempts (so a request times out after 1050 ms) and guards optimistic state for 1550 ms.
 */
object DispatcherSpec extends ZIOSpecDefault:

  /** The first device. */
  val a: MacAddress = mac("aabbccdd0001")

  /** The second device. */
  val b: MacAddress = mac("aabbccdd0002")

  /** The third device, which is never known. */
  val c: MacAddress = mac("aabbccdd0003")

  /** The IP address of the first device. */
  val ipA: InetAddress = ip("192.168.1.41")

  /** The IP address of the second device. */
  val ipB: InetAddress = ip("192.168.1.42")

  /** The IP address of the third device. */
  val ipC: InetAddress = ip("192.168.1.43")

  /** A brightness update. */
  val dim: Update = Update.Brightness(brightness(50))

  /** A temperature update. */
  val warm: Update = Update.Temperature(temperature(3000))

  /**
   * A dispatcher with its devices and network.
   *
   * @param dispatcher The dispatcher.
   * @param store      The known devices.
   * @param network    The recording network.
   */
  case class Fixture(dispatcher: Dispatcher, store: Devices, network: RecordingNetwork):

    /** Makes a device known at an IP address, in the specified state if any. */
    def known(macAddress: MacAddress, inetAddress: InetAddress, state: Option[Boolean] = Some(true)): UIO[Unit] =
      settings(macAddress, 0L).flatMap(store.merge(inetAddress, _)) *>
        ZIO.foreachDiscard(state)(on => pilot(macAddress, 0L, on).flatMap(store.merge(inetAddress, _))).unit

    /** Returns the setPilot requests sent to an address. */
    def setPilots(inetAddress: InetAddress): UIO[Chunk[SetPilotRequest]] =
      network.sentTo(inetAddress).map(_.collect { case request: SetPilotRequest => request })

    /** Returns the getPilot requests sent to an address. */
    def getPilots(inetAddress: InetAddress): UIO[Chunk[GetPilotRequest]] =
      network.sentTo(inetAddress).map(_.collect { case request: GetPilotRequest => request })

    /** Returns the correlation ID of the latest setPilot request sent to an address. */
    def lastSetPilot(inetAddress: InetAddress): UIO[Int] = setPilots(inetAddress).map(_.last.id.get)

    /** Returns the state of a device. */
    def state(macAddress: MacAddress): UIO[State] = store.snapshot.map(_(macAddress))

  /**
   * Creates a dispatcher.
   *
   * @param invocationTimeout The time after which an invocation or an undelivered update is abandoned.
   * @param retryBackoffs     The time to wait before each retry.
   */
  def fixture(invocationTimeout: Long = 30000L, retryBackoffs: List[Long] = 200L :: 350L :: Nil): URIO[Scope, Fixture] =
    for
      store <- Devices.make
      network <- RecordingNetwork.make
      clock <- ZIO.clock
      dispatcher <- Dispatcher.make(
        Duration.fromMillis(50L),
        Duration.fromMillis(5L),
        Duration.fromMillis(invocationTimeout),
        Duration.fromMillis(500L),
        Duration.fromMillis(500L),
        retryBackoffs.map(Duration.fromMillis),
        store,
        network,
        clock
      )
    yield Fixture(dispatcher, store, network)

  override def spec: Spec[TestEnvironment & Scope, Any] = suite("DispatcherSpec")(
    suite("requests")(
      test("send paces requests across devices and replaces requests with the same method") {
        for
          f <- fixture()
          _ <- f.known(a, ipA) *> f.known(b, ipB)
          _ <- f.dispatcher.send(List(a, b), GetSystemConfigRequest())
          _ <- settle
          firstToA <- f.network.sentTo(ipA)
          firstToB <- f.network.sentTo(ipB)
          _ <- advance(5L)
          pacedToB <- f.network.sentTo(ipB)
          _ <- f.dispatcher.send(List(a), GetSystemConfigRequest())
          _ <- advance(200L)
          toA <- f.network.sentTo(ipA)
        yield assertTrue(
          firstToA.size == 1,
          firstToB.isEmpty,
          pacedToB.size == 1,
          toA.size == 3,
          toA.map(_.id).distinct.size == 2,
          toA.drop(1).forall(_.id == toA(1).id)
        )
      },
      test("ensure skips devices that already have a request with the same method in flight") {
        for
          f <- fixture()
          _ <- f.known(a, ipA) *> f.known(b, ipB)
          _ <- f.dispatcher.send(List(a), GetPilotRequest())
          _ <- f.dispatcher.ensure(List(a, b), GetPilotRequest())
          _ <- settle
          toA <- f.getPilots(ipA)
          toB <- f.getPilots(ipB)
        yield assertTrue(toA.size == 1, toB.size == 1)
      },
      test("requests are retried until they time out, and an unanswered getPilot marks the device unreachable") {
        for
          f <- fixture()
          _ <- f.known(a, ipA) *> f.known(b, ipB)
          _ <- f.dispatcher.send(List(a), GetPilotRequest())
          _ <- f.dispatcher.send(List(b), GetSystemConfigRequest())
          _ <- advance(1050L)
          toA <- f.network.sentTo(ipA)
          toB <- f.network.sentTo(ipB)
          stateA <- f.state(a)
          stateB <- f.state(b)
          logs <- warnings
        yield assertTrue(
          toA.size == 3,
          toB.size == 3,
          stateA.state.isEmpty,
          stateB.state.contains(true),
          logs.count(_.startsWith("Request timed out")) == 2
        )
      },
      test("requests to devices with unknown IP addresses broadcast discovery and wait for it") {
        for
          f <- fixture()
          _ <- f.dispatcher.send(List(c), GetPilotRequest())
          _ <- settle
          broadcasts <- f.network.broadcasts
          _ <- advance(200L)
          unsent <- f.network.published.get.map(_.size)
          _ <- f.known(c, ipC, None)
          _ <- advance(350L)
          toC <- f.network.sentTo(ipC)
          logs <- warnings
        yield assertTrue(
          broadcasts == Chunk(GetPilotRequest()),
          unsent == 1,
          toC.size == 1,
          logs.exists(_.startsWith("Unable to resolve IP address"))
        )
      },
      test("complete sorts responses by the request they answer") {
        for
          f <- fixture()
          _ <- f.known(a, ipA)
          _ <- f.dispatcher.send(List(a), GetPilotRequest())
          id <- f.dispatcher.ensure(Nil, GetPilotRequest()) *> settle *> f.getPilots(ipA).map(_.head.id.get)
          target <- f.dispatcher.targetOf(id)
          unsolicited <- f.dispatcher.complete(None, a)
          unknown <- f.dispatcher.complete(Some(-1), a)
          wrongDevice <- f.dispatcher.complete(Some(id), b)
          answered <- f.dispatcher.complete(Some(id), a)
          again <- f.dispatcher.complete(Some(id), a)
          gone <- f.dispatcher.targetOf(id)
        yield assertTrue(
          target.contains(a),
          unsolicited == Completion.Unsolicited,
          unknown == Completion.Stale,
          wrongDevice == Completion.Stale,
          answered == Completion.Answered(id, Nil, 0L),
          again == Completion.Stale,
          gone.isEmpty
        )
      },
      test("expireStale abandons requests and updates that are too old") {
        for
          f <- fixture(invocationTimeout = 100L, retryBackoffs = 10000L :: Nil)
          _ <- f.known(a, ipA) *> f.known(b, ipB)
          _ <- f.dispatcher.send(List(a), GetSystemConfigRequest())
          _ <- f.dispatcher.sendUpdate(List(a), dim)
          _ <- advance(200L)
          _ <- f.dispatcher.sendUpdate(List(b), dim)
          _ <- settle
          oldIds <- f.network.sentTo(ipA).map(_.flatMap(_.id))
          freshId <- f.lastSetPilot(ipB)
          _ <- f.dispatcher.expireStale(250L)
          oldTargets <- ZIO.foreach(oldIds)(f.dispatcher.targetOf)
          freshTarget <- f.dispatcher.targetOf(freshId)
          _ <- f.dispatcher.redeliver(a)
          _ <- f.dispatcher.redeliver(b)
          _ <- advance(10000L)
          toA <- f.network.sentTo(ipA)
          toB <- f.setPilots(ipB)
        yield assertTrue(
          oldIds.size == 2,
          oldTargets.forall(_.isEmpty),
          freshTarget.contains(b),
          toA.size == 2,
          toB.size == 2
        )
      }
    ),
    suite("updates")(
      test("sendUpdate applies the update optimistically and sends it") {
        for
          f <- fixture()
          _ <- f.known(a, ipA)
          _ <- f.dispatcher.sendUpdate(List(a, a), dim)
          assumed <- f.state(a)
          _ <- settle
          sent <- f.setPilots(ipA)
        yield assertTrue(
          assumed.brightness.contains(brightness(50)),
          assumed.authoritativeUntil.contains(1550L),
          sent.size == 1,
          sent.head == SetPilotRequest(state = Some(true), dimming = Some(50), id = sent.head.id)
        )
      },
      test("sendUpdate to a device with an unknown IP address does not apply it") {
        for
          f <- fixture()
          _ <- f.dispatcher.sendUpdate(List(c), dim)
          _ <- settle
          devices <- f.store.snapshot
          broadcasts <- f.network.broadcasts
        yield assertTrue(devices.isEmpty, broadcasts == Chunk(GetPilotRequest()))
      },
      test("a newer update is combined with the one in flight and waits for the coalescing window") {
        for
          f <- fixture()
          _ <- f.known(a, ipA)
          _ <- f.dispatcher.send(List(a), GetPilotRequest())
          _ <- settle
          _ <- f.dispatcher.sendUpdate(List(a), dim)
          _ <- settle
          first <- f.lastSetPilot(ipA)
          _ <- f.dispatcher.sendUpdate(List(a), warm)
          _ <- settle
          held <- f.setPilots(ipA)
          _ <- advance(50L)
          combined <- f.setPilots(ipA).map(_.last)
          _ <- advance(200L)
          sent <- f.setPilots(ipA)
          reads <- f.getPilots(ipA)
        yield assertTrue(
          held.size == 1,
          combined == SetPilotRequest(state = Some(true), dimming = Some(50), temp = Some(3000), id = combined.id),
          combined.id.get != first,
          sent.count(_.id.contains(first)) == 1,
          sent.size == 3,
          reads.size == 1
        )
      },
      test("confirm drops the guard and reads the state only if the device does not push it") {
        for
          f <- fixture()
          _ <- f.known(a, ipA) *> f.known(b, ipB)
          _ <- f.dispatcher.sendUpdate(List(a, b), dim)
          _ <- settle
          idA <- f.lastSetPilot(ipA)
          idB <- f.lastSetPilot(ipB)
          _ <- f.dispatcher.complete(Some(idA), a) *> f.dispatcher.confirm(a, idA, 0L)
          _ <- f.dispatcher.complete(Some(idB), b) *> f.dispatcher.confirm(b, idB, 0L)
          guard <- f.state(a).map(_.authoritativeUntil)
          _ <- advance(100L)
          _ <- pilot(b, 100L, pushed = true).flatMap(f.store.merge(ipB, _))
          _ <- advance(400L)
          readsA <- f.getPilots(ipA)
          readsB <- f.getPilots(ipB)
          _ <- f.dispatcher.redeliver(a)
          _ <- advance(1050L)
          sentA <- f.setPilots(ipA)
        yield assertTrue(guard.isEmpty, readsA.size == 1, readsB.isEmpty, sentA.size == 1)
      },
      test("confirm without a delivery still reads the state, replacing any read in flight") {
        for
          f <- fixture()
          _ <- f.known(a, ipA)
          _ <- f.dispatcher.send(List(a), GetPilotRequest())
          _ <- f.dispatcher.send(List(a), GetSystemConfigRequest())
          _ <- settle
          _ <- f.dispatcher.confirm(a, 1, 0L)
          _ <- advance(500L)
          reads <- f.getPilots(ipA)
        yield assertTrue(reads.size == 2, reads.map(_.id).distinct.size == 2)
      },
      test("turning a device off holds the earlier changes until it is turned on again") {
        for
          f <- fixture()
          _ <- f.known(a, ipA)
          _ <- f.dispatcher.sendUpdate(List(a), dim)
          _ <- f.dispatcher.sendUpdate(List(a), Update.Status(Status.Disabled))
          _ <- advance(50L)
          off <- f.setPilots(ipA).map(_.last)
          assumedOff <- f.state(a).map(_.state)
          _ <- f.dispatcher.complete(off.id, a) *> f.dispatcher.confirm(a, off.id.get, 50L)
          _ <- f.dispatcher.redeliver(a)
          _ <- f.dispatcher.sendUpdate(List(a), Update.Enabled(true))
          _ <- advance(50L)
          on <- f.setPilots(ipA).map(_.last)
        yield assertTrue(
          off == SetPilotRequest(state = Some(false), id = off.id),
          assumedOff.contains(false),
          on == SetPilotRequest(state = Some(true), dimming = Some(50), id = on.id)
        )
      },
      test("held changes are dropped when the device reports that it is on") {
        for
          f <- fixture()
          _ <- f.known(a, ipA)
          _ <- f.dispatcher.sendUpdate(List(a), dim)
          _ <- f.dispatcher.sendUpdate(List(a), Update.Enabled(false))
          _ <- advance(50L)
          off <- f.lastSetPilot(ipA)
          _ <- f.dispatcher.complete(Some(off), a) *> f.dispatcher.confirm(a, off, 50L)
          _ <- pilot(a, 60L, state = true).flatMap(f.store.merge(ipA, _))
          _ <- f.dispatcher.redeliver(a)
          _ <- f.dispatcher.sendUpdate(List(a), Update.Enabled(true))
          _ <- advance(50L)
          on <- f.setPilots(ipA).map(_.last)
        yield assertTrue(on == SetPilotRequest(state = Some(true), id = on.id))
      },
      test("an update that times out is parked, reconciled, and redelivered only once") {
        for
          f <- fixture()
          _ <- f.known(a, ipA)
          _ <- f.dispatcher.sendUpdate(List(a), dim)
          _ <- advance(1050L)
          guard <- f.state(a).map(_.authoritativeUntil)
          reads <- f.getPilots(ipA)
          _ <- f.dispatcher.redeliver(a)
          _ <- settle
          redelivered <- f.setPilots(ipA)
          _ <- advance(1050L)
          _ <- f.dispatcher.redeliver(a)
          _ <- advance(1050L)
          sent <- f.setPilots(ipA)
        yield assertTrue(
          guard.isEmpty,
          reads.size == 1,
          redelivered.size == 4,
          redelivered.last.copy(id = None) == SetPilotRequest(state = Some(true), dimming = Some(50)),
          sent.size == 6
        )
      },
      test("parked updates that are too old are neither redelivered nor combined with new ones") {
        for
          f <- fixture(invocationTimeout = 100L)
          _ <- f.known(a, ipA) *> f.known(b, ipB)
          _ <- f.dispatcher.sendUpdate(List(a, b), dim)
          _ <- settle
          _ <- f.dispatcher.cancel(Set(a, b))
          _ <- advance(200L)
          _ <- f.dispatcher.redeliver(a)
          _ <- f.dispatcher.redeliver(a)
          _ <- f.dispatcher.sendUpdate(List(b), warm)
          _ <- settle
          toA <- f.setPilots(ipA)
          toB <- f.setPilots(ipB).map(_.last)
        yield assertTrue(toA.size == 1, toB == SetPilotRequest(state = Some(true), temp = Some(3000), id = toB.id))
      },
      test("reject reconciles the rejected update unless a newer one is in flight") {
        for
          f <- fixture()
          _ <- f.known(a, ipA)
          _ <- f.dispatcher.sendUpdate(List(a), dim)
          _ <- settle
          first <- f.lastSetPilot(ipA)
          _ <- f.dispatcher.sendUpdate(List(a), warm)
          _ <- advance(50L)
          second <- f.lastSetPilot(ipA)
          _ <- f.dispatcher.confirm(a, first, 50L)
          _ <- f.dispatcher.reject(a, first)
          _ <- settle
          ignored <- f.getPilots(ipA)
          _ <- f.dispatcher.reject(a, second)
          _ <- advance(600L)
          reads <- f.getPilots(ipA)
          _ <- f.dispatcher.redeliver(a)
          _ <- settle
          sent <- f.setPilots(ipA)
        yield assertTrue(ignored.isEmpty, reads.map(_.id).distinct.size == 1, sent.map(_.id).distinct.size == 2)
      },
      test("recheck reads the state unless an update is in flight") {
        for
          f <- fixture()
          _ <- f.known(a, ipA)
          _ <- f.dispatcher.recheck(a)
          _ <- settle
          read <- f.getPilots(ipA)
          _ <- f.dispatcher.sendUpdate(List(a), dim)
          _ <- f.dispatcher.recheck(a)
          _ <- settle
          reads <- f.getPilots(ipA)
        yield assertTrue(read.size == 1, reads.size == 1)
      },
      test("cancel parks the cancelled updates so they can be redelivered") {
        for
          f <- fixture()
          _ <- f.known(a, ipA)
          _ <- f.dispatcher.cancel(Set(a))
          _ <- f.dispatcher.sendUpdate(List(a), dim)
          _ <- settle
          _ <- f.dispatcher.cancel(Set(a), _ => false)
          _ <- f.dispatcher.redeliver(a)
          _ <- settle
          kept <- f.setPilots(ipA)
          _ <- f.dispatcher.cancel(Set(a))
          _ <- f.dispatcher.redeliver(a)
          _ <- advance(50L)
          sent <- f.setPilots(ipA)
        yield assertTrue(kept.size == 1, sent.size == 2, sent.map(_.id).distinct.size == 2)
      },
      test("supersede drops undelivered updates") {
        for
          f <- fixture()
          _ <- f.known(a, ipA)
          _ <- f.dispatcher.sendUpdate(List(a), dim)
          _ <- settle
          _ <- f.dispatcher.supersede(a)
          _ <- f.dispatcher.redeliver(a)
          _ <- advance(1050L)
          sent <- f.setPilots(ipA)
          reads <- f.getPilots(ipA)
        yield assertTrue(sent.size == 1, reads.isEmpty)
      },
      test("forget drops the update history of a device") {
        for
          f <- fixture()
          _ <- f.known(a, ipA)
          _ <- f.dispatcher.forget(a)
          _ <- f.dispatcher.sendUpdate(List(a), dim)
          _ <- settle
          _ <- f.dispatcher.forget(a)
          _ <- advance(1050L)
          _ <- f.dispatcher.redeliver(a)
          _ <- settle
          sent <- f.setPilots(ipA)
          reads <- f.getPilots(ipA)
        yield assertTrue(sent.size == 3, reads.size == 1)
      }
    ),
    suite("helpers")(
      test("compact drops the updates that a later one fully replaces") {
        val white = Update.Status(Status.White(Temperature.Warmest, brightness(50)))
        val red = Update.Color(color(255, 0, 0))
        val slow = Update.Speed(speed(20))
        val fast = Update.Speed(speed(40))
        val bright = Update.Brightness(brightness(100))
        val ocean = Update.Scene(Scene.Dynamic.Ocean)
        val party = Update.Dynamic(Scene.Dynamic.Party, speed(30))
        assertTrue(
          Dispatcher.compact(Nil, Update.Status(Status.Disabled)) == Update.Enabled(false) :: Nil,
          Dispatcher.compact(dim :: warm :: Nil, white) == white :: Nil,
          Dispatcher.compact(Update.Enabled(true) :: dim :: Nil, Update.Enabled(false)) == dim :: Update.Enabled(false) :: Nil,
          Dispatcher.compact(slow :: dim :: Nil, fast) == dim :: fast :: Nil,
          Dispatcher.compact(Update.Enabled(false) :: dim :: Nil, warm) == dim :: warm :: Nil,
          Dispatcher.compact(dim :: Nil, bright) == bright :: Nil,
          Dispatcher.compact(warm :: ocean :: party :: slow :: Nil, red) == red :: Nil,
          Dispatcher.compact(warm :: Nil, dim) == warm :: dim :: Nil,
          Dispatcher.compact(white :: Nil, dim) == white :: dim :: Nil
        )
      },
      test("combine merges updates into one request") {
        assertTrue(
          Dispatcher.combine(dim :: warm :: Nil) == SetPilotRequest(state = Some(true), dimming = Some(50), temp = Some(3000))
        )
      },
      test("deliveries hold updates only if the device turns itself off after other changes") {
        def delivery(updates: List[Update]) = Delivery(updates, 0L, Delivery.Stage.Parked, redelivered = false)
        assertTrue(
          delivery(dim :: Update.Enabled(false) :: Nil).holds,
          !delivery(Update.Enabled(false) :: Nil).holds,
          !delivery(dim :: Nil).holds,
          Delivery.Stage.Sending(1).sends(1),
          !Delivery.Stage.Sending(1).sends(2),
          !Delivery.Stage.Held.sends(1)
        )
      },
      test("parked parks a delivery only if its invocation was cancelled") {
        val sending = Delivery(dim :: Nil, 0L, Delivery.Stage.Sending(5), redelivered = false)
        for
          other <- Invocation.make(a, 0L, SetPilotMethod, dim :: Nil)
        yield assertTrue(
          Dispatcher.parked(None, other :: Nil).isEmpty,
          Dispatcher.parked(Some(sending), other :: Nil).contains(sending),
          Dispatcher.parked(Some(sending), Nil).contains(sending)
        )
      },
      test("parked parks a delivery whose invocation was cancelled") {
        for
          invocation <- Invocation.make(a, 0L, SetPilotMethod, dim :: Nil)
          sending = Delivery(dim :: Nil, 0L, Delivery.Stage.Sending(invocation.id), redelivered = false)
        yield assertTrue(Dispatcher.parked(Some(sending), invocation :: Nil).contains(sending.copy(stage = Delivery.Stage.Parked)))
      }
    )
  )
