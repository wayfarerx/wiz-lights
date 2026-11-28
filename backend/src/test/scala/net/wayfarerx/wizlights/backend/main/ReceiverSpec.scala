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

import model.*
import protocol.*

import DispatcherSpec.{a, b, c, dim, ipA, ipB, ipC, Fixture}
import RecordingNetwork.*

/**
 * Specifications for the receiver.
 *
 * The receiver runs over a dispatcher fixture with a local host for the first device. Settings are read again after
 * an hour unless stated otherwise.
 */
object ReceiverSpec extends ZIOSpecDefault:

  /** An error payload. */
  val failure: ErrorResponsePayload = ErrorResponsePayload(Some(-32600), Some("Invalid request"))

  /**
   * Creates and runs a receiver over a dispatcher fixture.
   *
   * @param settingsMaxAge The age in milliseconds after which device settings are read again.
   * @return The dispatcher fixture.
   */
  def receiver(settingsMaxAge: Long = 3600000L): URIO[Scope, Fixture] = for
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
    _ <- Receiver(Duration.fromMillis(settingsMaxAge), f.store, f.dispatcher, registrar, f.network, clock).run
  yield f

  /** Delivers a response and waits for it to be handled. */
  def receive(f: Fixture, address: InetAddress, response: Response): UIO[Unit] =
    f.network.receive(address, response) *> settle

  /** Returns the requests of a type sent to an address. */
  def sent[R <: Request](f: Fixture, address: InetAddress)(using tag: reflect.ClassTag[R]): UIO[Chunk[R]] =
    f.network.sentTo(address).map(_.collect { case tag(request) => request })

  /** Returns the correlation ID of the latest request of a type sent to an address. */
  def lastId[R <: Request](f: Fixture, address: InetAddress)(using reflect.ClassTag[R]): UIO[Option[Int]] =
    sent[R](f, address).map(_.last.id)

  /** Returns the messages logged at error level so far. */
  val errors: UIO[Chunk[String]] = ZTestLogger.logOutput.map(_.filter(_.logLevel == LogLevel.Error).map(_.message()))

  /** A getPilot payload for a device. */
  def pilotOf(macAddress: String, state: Boolean = true): GetPilotResponsePayload =
    GetPilotResponsePayload(macAddress, -50, state)

  override def spec: Spec[TestEnvironment & Scope, Any] = suite("ReceiverSpec")(
    suite("firstBeat")(
      test("re-registers with a restarted device, redelivers its updates and reads its state and settings") {
        for
          f <- receiver(settingsMaxAge = 0L)
          _ <- f.known(a, ipA)
          _ <- f.store.merge(ipA, Changes.Registered(a, 0L, Some(LocalIp)))
          _ <- f.dispatcher.sendUpdate(List(a), dim)
          _ <- settle
          _ <- receive(f, ipA, FirstBeatResponse(Right(FirstBeatResponsePayload(a, homeId = Some(1)))))
          _ <- advance(50L)
          state <- f.state(a)
          updates <- f.setPilots(ipA)
          registrations <- sent[RegistrationRequest](f, ipA)
          reads <- f.getPilots(ipA)
          settings <- sent[GetSystemConfigRequest](f, ipA)
        yield assertTrue(
          state.registration.isEmpty,
          state.home == Home.from(1).toOption,
          updates.map(_.id).distinct.size == 2,
          registrations.size == 1,
          reads.size == 1,
          settings.size == 1
        )
      },
      test("does not read fresh settings again") {
        for
          f <- receiver()
          _ <- receive(f, ipA, FirstBeatResponse(Right(FirstBeatResponsePayload(a))))
          settings <- sent[GetSystemConfigRequest](f, ipA)
          reads <- f.getPilots(ipA)
        yield assertTrue(settings.isEmpty, reads.size == 1)
      },
      test("ignores an invalid payload and logs an error") {
        for
          f <- receiver()
          _ <- f.known(a, ipA)
          _ <- receive(f, ipA, FirstBeatResponse(Right(FirstBeatResponsePayload("nope"))))
          _ <- receive(f, ipA, FirstBeatResponse(Left(failure)))
          published <- f.network.published.get
          logs <- warnings
        yield assertTrue(
          published.isEmpty,
          logs.contains("Unable to interpret first beat changes."),
          logs.contains("Received firstBeat response error -32600: Invalid request")
        )
      }
    ),
    suite("getSystemConfig")(
      test("merges the settings a request asked for and reads the state if it is unknown") {
        for
          f <- receiver()
          _ <- f.known(a, ipA, None)
          _ <- f.dispatcher.send(List(a), GetSystemConfigRequest())
          _ <- settle
          id <- lastId[GetSystemConfigRequest](f, ipA)
          _ <- advance(10L)
          _ <- receive(f, ipA, GetSystemConfigResponse(Right(GetSystemConfigResponsePayload(a, roomId = Some(2))), id))
          state <- f.state(a)
          reads <- f.getPilots(ipA)
          registrations <- sent[RegistrationRequest](f, ipA)
        yield assertTrue(
          state.room == Room.from(2).toOption,
          state.settingsUpdatedAt.contains(0L),
          reads.size == 1,
          registrations.size == 1
        )
      },
      test("learns about a new device from an unsolicited answer") {
        for
          f <- receiver()
          _ <- advance(10L)
          _ <- receive(f, ipB, GetSystemConfigResponse(Right(GetSystemConfigResponsePayload(b))))
          state <- f.state(b)
          reads <- f.getPilots(ipB)
        yield assertTrue(state.inetAddress.contains(ipB), state.settingsUpdatedAt.contains(10L), reads.size == 1)
      },
      test("does not read the state if it is known") {
        for
          f <- receiver()
          _ <- f.known(a, ipA)
          _ <- receive(f, ipA, GetSystemConfigResponse(Right(GetSystemConfigResponsePayload(a))))
          reads <- f.getPilots(ipA)
        yield assertTrue(reads.isEmpty)
      },
      test("only marks the device seen for an answer to a request that is no longer in flight") {
        for
          f <- receiver()
          _ <- f.known(a, ipA)
          _ <- advance(10L)
          _ <- receive(f, ipA, GetSystemConfigResponse(Right(GetSystemConfigResponsePayload(a, roomId = Some(2))), Some(-1)))
          state <- f.state(a)
        yield assertTrue(state.room.isEmpty, state.lastSeen.contains(10L))
      },
      test("ignores answers from unknown devices with invalid payloads, and logs invalid payloads from known ones") {
        for
          f <- receiver()
          _ <- f.known(a, ipA)
          _ <- receive(f, ipC, GetSystemConfigResponse(Right(GetSystemConfigResponsePayload("nope"))))
          _ <- receive(f, ipA, GetSystemConfigResponse(Right(GetSystemConfigResponsePayload("nope"))))
          _ <- receive(f, ipA, GetSystemConfigResponse(Left(ErrorResponsePayload(Some(1), None))))
          devices <- f.store.snapshot
          logs <- warnings
        yield assertTrue(
          devices.keySet == Set(a),
          logs.contains("Unable to interpret get system config changes."),
          logs.contains("Received getSystemConfig response error 1.")
        )
      }
    ),
    suite("getPilot")(
      test("merges the state a request asked for and reads stale settings") {
        for
          f <- receiver(settingsMaxAge = 0L)
          _ <- f.known(a, ipA, None)
          _ <- f.dispatcher.send(List(a), GetPilotRequest())
          _ <- settle
          id <- f.getPilots(ipA).map(_.last.id)
          _ <- receive(f, ipA, GetPilotResponse(Right(pilotOf(a, state = false)), id))
          state <- f.state(a)
          settings <- sent[GetSystemConfigRequest](f, ipA)
          registrations <- sent[RegistrationRequest](f, ipA)
        yield assertTrue(state.state.contains(false), settings.size == 1, registrations.size == 1)
      },
      test("does not read fresh settings, and logs invalid payloads") {
        for
          f <- receiver()
          _ <- f.known(a, ipA, None)
          _ <- receive(f, ipA, GetPilotResponse(Right(pilotOf(a))))
          _ <- receive(f, ipA, GetPilotResponse(Right(pilotOf("nope"))))
          _ <- receive(f, ipC, GetPilotResponse(Right(pilotOf("nope"))))
          _ <- receive(f, ipA, GetPilotResponse(Left(ErrorResponsePayload(None, Some("busy")))))
          state <- f.state(a)
          settings <- sent[GetSystemConfigRequest](f, ipA)
          logs <- warnings
        yield assertTrue(
          state.state.contains(true),
          settings.isEmpty,
          logs.contains("Unable to interpret get pilot changes."),
          logs.contains("Received getPilot response error: busy")
        )
      }
    ),
    suite("syncPilot")(
      test("a change made elsewhere supersedes undelivered updates") {
        for
          f <- receiver()
          _ <- f.known(a, ipA)
          _ <- f.dispatcher.sendUpdate(List(a), dim)
          _ <- settle
          _ <- receive(f, ipA, SyncPilotResponse(Right(SyncPilotResponsePayload(a, -50, state = false, src = Some("wfa")))))
          _ <- advance(1050L)
          state <- f.state(a)
          updates <- f.setPilots(ipA)
        yield assertTrue(state.state.contains(false), state.pushedAt.contains(0L), updates.size == 1)
      },
      test("a heartbeat does not supersede undelivered updates, and stale settings are read") {
        for
          f <- receiver(settingsMaxAge = 0L)
          _ <- f.known(a, ipA)
          _ <- f.dispatcher.sendUpdate(List(a), dim)
          _ <- settle
          _ <- receive(f, ipA, SyncPilotResponse(Right(SyncPilotResponsePayload(a, -50, state = false, src = Some("hb")))))
          _ <- advance(200L)
          state <- f.state(a)
          updates <- f.setPilots(ipA)
          settings <- sent[GetSystemConfigRequest](f, ipA)
        yield assertTrue(state.state.contains(true), updates.size == 2, settings.map(_.id).distinct.size == 1)
      },
      test("logs invalid payloads") {
        for
          f <- receiver()
          _ <- f.known(a, ipA)
          _ <- receive(f, ipA, SyncPilotResponse(Right(SyncPilotResponsePayload("nope", -50, state = false))))
          _ <- receive(f, ipA, SyncPilotResponse(Left(ErrorResponsePayload(None, None))))
          logs <- warnings
        yield assertTrue(
          logs.contains("Unable to interpret sync pilot changes."),
          logs.contains("Received syncPilot response error.")
        )
      }
    ),
    suite("registration")(
      test("records a successful registration") {
        for
          f <- receiver()
          _ <- f.known(a, ipA)
          _ <- f.dispatcher.send(List(a), RegistrationRequest(LocalMac, LocalIp))
          _ <- settle
          id <- lastId[RegistrationRequest](f, ipA)
          _ <- advance(10L)
          _ <- receive(f, ipA, RegistrationResponse(Right(RegistrationResponsePayload(true)), id))
          state <- f.state(a)
        yield assertTrue(state.registration.contains(0L), state.registeredLocalIp.contains(LocalIp))
      },
      test("logs a failed registration") {
        for
          f <- receiver()
          _ <- f.known(a, ipA)
          _ <- advance(10L)
          _ <- receive(f, ipA, RegistrationResponse(Right(RegistrationResponsePayload(false))))
          _ <- receive(f, ipC, RegistrationResponse(Right(RegistrationResponsePayload(true))))
          _ <- receive(f, ipA, RegistrationResponse(Left(failure)))
          state <- f.state(a)
          devices <- f.store.snapshot
          logs <- warnings
        yield assertTrue(
          state.registration.isEmpty,
          state.lastSeen.contains(10L),
          devices.keySet == Set(a),
          logs.exists(_.startsWith("A registration request failed")),
          logs.contains("Received registration response error -32600: Invalid request")
        )
      }
    ),
    suite("setPilot")(
      test("an acknowledged update is confirmed") {
        for
          f <- receiver()
          _ <- f.known(a, ipA)
          _ <- f.dispatcher.sendUpdate(List(a), dim)
          _ <- settle
          id <- f.setPilots(ipA).map(_.last.id)
          _ <- receive(f, ipA, SetPilotResponse(Right(SetPilotResponsePayload(true)), id))
          state <- f.state(a)
          _ <- advance(500L)
          reads <- f.getPilots(ipA)
        yield assertTrue(state.authoritativeUntil.isEmpty, state.brightness.contains(brightness(50)), reads.size == 1)
      },
      test("an acknowledged update to a device that was forgotten is applied again") {
        for
          f <- receiver()
          _ <- f.known(a, ipA)
          _ <- f.dispatcher.sendUpdate(List(a), dim)
          _ <- settle
          id <- f.setPilots(ipA).map(_.last.id)
          _ <- f.store.purge(Long.MaxValue)
          _ <- receive(f, ipA, SetPilotResponse(Right(SetPilotResponsePayload(true)), id))
          state <- f.state(a)
        yield assertTrue(state.brightness.contains(brightness(50)), state.inetAddress.contains(ipA))
      },
      test("a rejected update is reconciled") {
        for
          f <- receiver()
          _ <- f.known(a, ipA)
          _ <- f.dispatcher.sendUpdate(List(a), dim)
          _ <- settle
          id <- f.setPilots(ipA).map(_.last.id)
          _ <- receive(f, ipA, SetPilotResponse(Right(SetPilotResponsePayload(false)), id))
          state <- f.state(a)
          reads <- f.getPilots(ipA)
          logs <- warnings
        yield assertTrue(
          state.authoritativeUntil.isEmpty,
          reads.size == 1,
          logs.exists(_.startsWith("A setPilot request failed"))
        )
      },
      test("an untraceable failure rechecks the state, and an untraceable success only marks the device seen") {
        for
          f <- receiver()
          _ <- f.known(a, ipA)
          _ <- f.known(b, ipB)
          _ <- advance(10L)
          _ <- receive(f, ipA, SetPilotResponse(Right(SetPilotResponsePayload(false))))
          _ <- receive(f, ipB, SetPilotResponse(Right(SetPilotResponsePayload(true))))
          _ <- receive(f, ipC, SetPilotResponse(Right(SetPilotResponsePayload(true))))
          _ <- receive(f, ipB, SetPilotResponse(Left(ErrorResponsePayload(None, None))))
          readsA <- f.getPilots(ipA)
          stateB <- f.state(b)
          devices <- f.store.snapshot
        yield assertTrue(readsA.size == 1, stateB.lastSeen.contains(10L), devices.keySet == Set(a, b))
      }
    ),
    suite("errors")(
      test("an error answering an update rejects it") {
        for
          f <- receiver()
          _ <- f.known(a, ipA)
          _ <- f.dispatcher.sendUpdate(List(a), dim)
          _ <- settle
          id <- f.setPilots(ipA).map(_.last.id)
          _ <- receive(f, ipA, ErrorResponse(failure, id, Some(SetPilotMethod)))
          state <- f.state(a)
          reads <- f.getPilots(ipA)
        yield assertTrue(state.authoritativeUntil.isEmpty, reads.size == 1)
      },
      test("an untraceable setPilot error rechecks the state, and other errors only mark the device seen") {
        for
          f <- receiver()
          _ <- f.known(a, ipA)
          _ <- f.known(b, ipB)
          _ <- advance(10L)
          _ <- receive(f, ipA, ErrorResponse(failure, None, Some(SetPilotMethod)))
          _ <- receive(f, ipB, ErrorResponse(ErrorResponsePayload(None, None)))
          readsA <- f.getPilots(ipA)
          stateB <- f.state(b)
          logs <- warnings
        yield assertTrue(readsA.size == 1, stateB.lastSeen.contains(10L), logs.contains("Received unknown response error."))
      }
    ),
    test("a defect while handling one response does not stop the handling of later ones") {
      for
        f <- receiver()
        _ <- f.known(a, ipA)
        _ <- f.network.failing.set(true)
        _ <- receive(f, ipA, RegistrationResponse(Right(RegistrationResponsePayload(true))))
        _ <- f.network.failing.set(false)
        _ <- receive(f, ipA, RegistrationResponse(Right(RegistrationResponsePayload(true))))
        state <- f.state(a)
        logs <- errors
      yield assertTrue(state.registration.contains(0L), logs.exists(_.startsWith("Unable to handle")))
    }
  )
