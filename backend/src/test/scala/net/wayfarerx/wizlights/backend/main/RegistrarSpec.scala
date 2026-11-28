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

import zio.{Chunk, Duration, Scope, UIO, URIO, ZIO}
import zio.test.*

import network.*
import protocol.*

import DispatcherSpec.{a, b, c, ipA, ipB, ipC, Fixture}
import RecordingNetwork.*

/**
 * Specifications for the registrar.
 *
 * Registrations last five minutes and are renewed after 45% of that, or after a minute without a push.
 */
object RegistrarSpec extends ZIOSpecDefault:

  /**
   * Creates a registrar over a dispatcher fixture, with a local host for the first two devices.
   *
   * @return The dispatcher fixture and the registrar.
   */
  def registrar: URIO[Scope, (Fixture, Registrar)] = for
    f <- DispatcherSpec.fixture()
    clock <- ZIO.clock
    _ <- f.network.localhosts.set(Map(ipA -> (LocalMac, LocalIp), ipB -> (LocalMac, LocalIp)))
  yield f -> Registrar(
    Duration.fromMillis(300000L),
    Duration.fromMillis(60000L),
    0.45,
    f.store,
    f.dispatcher,
    f.network,
    clock
  )

  /** Returns the registration requests sent to an address. */
  def registrations(f: Fixture, address: java.net.InetAddress): UIO[Chunk[RegistrationRequest]] =
    f.network.sentTo(address).map(_.collect { case request: RegistrationRequest => request })

  override def spec: Spec[TestEnvironment & Scope, Any] = suite("RegistrarSpec")(
    test("refreshInterval is half the registration lifetime or push timeout, whichever is shorter") {
      for (_, registrar) <- registrar
      yield assertTrue(registrar.refreshInterval == Duration.fromMillis(30000L))
    },
    test("refresh registers with the devices that are due, unless a registration is in flight") {
      for
        (f, registrar) <- registrar
        _ <- f.known(a, ipA) *> f.known(b, ipB) *> f.known(c, ipC)
        _ <- f.store.merge(ipB, Changes.Registered(b, 0L, Some(LocalIp)))
        _ <- registrar.refresh(List(a, b, c, mac("aabbccdd0004")))
        _ <- registrar.refresh(List(a))
        _ <- settle
        toA <- registrations(f, ipA)
        toB <- registrations(f, ipB)
        logs <- warnings
      yield assertTrue(
        toA.map(_.copy(id = None)) == Chunk(RegistrationRequest(LocalMac, LocalIp)),
        toB.isEmpty,
        logs.exists(log => log.startsWith("Unable to register with") && log.contains(c) && log.contains("aabbccdd0004"))
      )
    },
    test("force registers with every device, replacing registrations in flight") {
      for
        (f, registrar) <- registrar
        _ <- f.known(a, ipA) *> f.known(b, ipB)
        _ <- f.store.merge(ipB, Changes.Registered(b, 0L, Some(LocalIp)))
        _ <- registrar.refreshAll
        _ <- settle
        _ <- registrar.forceAll
        _ <- advance(5L)
        toA <- registrations(f, ipA)
        toB <- registrations(f, ipB)
      yield assertTrue(toA.map(_.id).distinct.size == 2, toB.size == 1)
    },
    test("deregisterAll asks every registered device that can be reached to stop pushing") {
      for
        (f, registrar) <- registrar
        _ <- f.known(a, ipA) *> f.known(b, ipB) *> f.known(c, ipC)
        _ <- f.store.merge(ipB, Changes.Registered(b, 0L, Some(LocalIp)))
        _ <- f.store.merge(ipC, Changes.Registered(c, 0L, Some(LocalIp)))
        _ <- registrar.deregisterAll
        published <- f.network.published.get
      yield assertTrue(published == Chunk(Outgoing.Send(Set(ipB), RegistrationRequest(LocalMac, LocalIp, register = false))))
    }
  )
