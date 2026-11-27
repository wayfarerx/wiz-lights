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

import zio.{Clock, Duration, IO, Scope, UIO, URIO, ZIO}

import model.*
import network.*
import protocol.*

/**
 * Handles the responses that devices send to this controller.
 *
 * Responses are handled one at a time, in the order they arrive. Handling a response never waits on the network, so
 * a single sequence keeps up with any realistic number of devices and holds no state per device.
 *
 * @param settingsMaxAge The age after which device settings are read again.
 * @param store          The known devices.
 * @param dispatcher     The dispatcher that tracks requests in flight.
 * @param registrar      The registrar that keeps this controller registered with devices.
 * @param network        The network service.
 * @param clock          The clock service.
 */
private final class Receiver(
  settingsMaxAge: Duration,
  store: Devices,
  dispatcher: Dispatcher,
  registrar: Registrar,
  network: Network,
  clock: Clock
):

  /**
   * Handles incoming responses in the background until the scope closes. A defect while handling one response is
   * logged, so it does not stop the handling of later ones.
   */
  def run: URIO[Scope, Unit] =
    network.subscribe.flatMap { stream =>
      stream
        .mapZIO(message => handle(message).catchAllCause(ZIO.logErrorCause(s"Unable to handle $message.", _)))
        .runDrain
        .forkScoped
        .unit
    }

  /**
   * Finds the MAC address of a responding device by the request it answers, else by its IP address.
   *
   * @param inetAddress The IP address the response came from.
   * @param id          The correlation ID of the response, if any.
   * @return The MAC address of the device if known.
   */
  private def resolve(inetAddress: InetAddress, id: Option[Int]): UIO[Option[MacAddress]] =
    id.fold(ZIO.none)(dispatcher.targetOf).flatMap {
      case Some(macAddress) => ZIO.some(macAddress)
      case None => store.macAddressOf(inetAddress)
    }

  /**
   * Handles an incoming message according to its type.
   *
   * @param message The incoming message.
   */
  private def handle(message: Incoming): UIO[Unit] =
    val address = message.address
    message.response match
      case FirstBeatResponse(payload, _) =>
        payload.fold(onError(FirstBeatMethod, address, None, _), onFirstBeat(address, _))
      case GetSystemConfigResponse(payload, id) =>
        payload.fold(onError(GetSystemConfigMethod, address, id, _), onGetSystemConfig(address, id, _))
      case GetPilotResponse(payload, id) =>
        payload.fold(onError(GetPilotMethod, address, id, _), onGetPilot(address, id, _))
      case SyncPilotResponse(payload, _) =>
        payload.fold(onError(SyncPilotMethod, address, None, _), onSyncPilot(address, _))
      case RegistrationResponse(payload, id) =>
        payload.fold(onError(RegistrationMethod, address, id, _), onRegistration(address, id, _))
      case SetPilotResponse(payload, id) =>
        payload.fold(onError(SetPilotMethod, address, id, _), onSetPilot(address, id, _))
      case ErrorResponse(error, id, method) =>
        onError(method.getOrElse("unknown"), address, id, error)

  /**
   * Handles a device that has just started: it has forgotten its registration and any update in flight, so it is
   * registered with again, its undelivered updates are sent again, and its state and settings are read.
   *
   * @param inetAddress The IP address of the device.
   * @param payload     The first beat payload.
   */
  private def onFirstBeat(inetAddress: InetAddress, payload: FirstBeatResponsePayload): UIO[Unit] =
    for
      now <- clock.millis
      changes <- interpret("first beat")(Changes.Settings.from(payload, now))
      _ <- ZIO.foreachDiscard(changes) { changes =>
        val target = changes.macAddress :: Nil
        for
          _ <- dispatcher.cancel(target.toSet)
          _ <- store.reset(changes.macAddress)
          state <- store.merge(inetAddress, changes, publish = false)
          _ <- dispatcher.redeliver(changes.macAddress)
          _ <- registrar.force(target)
          _ <- dispatcher.send(target, GetPilotRequest())
          _ <- ZIO.when(state.settingsStale(now, settingsMaxAge.toMillis)) {
            dispatcher.send(target, GetSystemConfigRequest())
          }
        yield ()
      }
    yield ()

  /**
   * Handles a device's settings, reading its state if that is still unknown.
   *
   * @param inetAddress The IP address of the device.
   * @param id          The correlation ID of the response.
   * @param payload     The getSystemConfig payload.
   */
  private def onGetSystemConfig(
    inetAddress: InetAddress,
    id: Option[Int],
    payload: GetSystemConfigResponsePayload
  ): UIO[Unit] =
    for
      now <- clock.millis
      macAddress <- resolve(inetAddress, id).map(_.orElse(MacAddress.from(payload.mac).toOption))
      _ <- ZIO.foreachDiscard(macAddress) { macAddress =>
        whenCurrent(id, macAddress, now) { observedAt =>
          interpret("get system config")(Changes.Settings.from(payload, observedAt)).flatMap {
            ZIO.foreachDiscard(_) { changes =>
              val target = changes.macAddress :: Nil
              for
                state <- store.merge(inetAddress, changes)
                _ <- dispatcher.redeliver(changes.macAddress)
                _ <- ZIO.when(state.status.isEmpty)(dispatcher.ensure(target, GetPilotRequest()))
                _ <- registrar.refresh(target)
              yield ()
            }
          }
        }
      }
    yield ()

  /**
   * Handles a device's state, reading its settings if they are stale.
   *
   * @param inetAddress The IP address of the device.
   * @param id          The correlation ID of the response.
   * @param payload     The getPilot payload.
   */
  private def onGetPilot(inetAddress: InetAddress, id: Option[Int], payload: GetPilotResponsePayload): UIO[Unit] =
    for
      now <- clock.millis
      macAddress <- resolve(inetAddress, id).map(_.orElse(MacAddress.from(payload.mac).toOption))
      _ <- ZIO.foreachDiscard(macAddress) { macAddress =>
        whenCurrent(id, macAddress, now) { observedAt =>
          interpret("get pilot")(Changes.Pilot.from(payload, observedAt)).flatMap {
            ZIO.foreachDiscard(_) { changes =>
              val target = changes.macAddress :: Nil
              for
                state <- store.merge(inetAddress, changes)
                _ <- dispatcher.redeliver(changes.macAddress)
                _ <- ZIO.when(state.settingsStale(now, settingsMaxAge.toMillis)) {
                  dispatcher.ensure(target, GetSystemConfigRequest())
                }
                _ <- registrar.refresh(target)
              yield ()
            }
          }
        }
      }
    yield ()

  /**
   * Handles a state change pushed by a registered device. A change made somewhere other than this controller
   * supersedes any update that this controller has not delivered yet, but a heartbeat does not.
   *
   * @param inetAddress The IP address of the device.
   * @param payload     The syncPilot payload.
   */
  private def onSyncPilot(inetAddress: InetAddress, payload: SyncPilotResponsePayload): UIO[Unit] =
    for
      now <- clock.millis
      changes <- interpret("sync pilot")(Changes.Pilot.from(payload, now))
      _ <- ZIO.foreachDiscard[Any, Nothing, Changes.Pilot](changes) { changes =>
        val target = changes.macAddress :: Nil
        for
          _ <- ZIO.when(changes.source.exists(source => source != Source.Udp && source != Source.Heartbeat)) {
            dispatcher.supersede(changes.macAddress)
          }
          state <- store.merge(inetAddress, changes, changes.source)
          _ <- dispatcher.redeliver(changes.macAddress)
          _ <- ZIO.when(state.settingsStale(now, settingsMaxAge.toMillis)) {
            dispatcher.ensure(target, GetSystemConfigRequest())
          }
          _ <- registrar.refresh(target)
        yield ()
      }
    yield ()

  /**
   * Handles a device's answer to a registration request.
   *
   * @param inetAddress The IP address of the device.
   * @param id          The correlation ID of the response.
   * @param payload     The registration payload.
   */
  private def onRegistration(
    inetAddress: InetAddress,
    id: Option[Int],
    payload: RegistrationResponsePayload
  ): UIO[Unit] =
    for
      macAddress <- resolve(inetAddress, id)
      now <- clock.millis
      localIp <- network.localhost(inetAddress).map(_.map(_._2))
      _ <- ZIO.foreachDiscard(macAddress) { macAddress =>
        whenCurrent(id, macAddress, now) { observedAt =>
          if payload.success then store.merge(inetAddress, Changes.Registered(macAddress, observedAt, localIp)).unit
          else store.touch(macAddress, now) *> ZIO.logWarning(s"A registration request failed for $macAddress.")
        }
      }
    yield ()

  /**
   * Handles a device's answer to an update. An acknowledged update is confirmed, which reads the device's state only
   * if the device does not push it. A rejected update is reconciled with the device's actual state.
   *
   * @param inetAddress The IP address of the device.
   * @param id          The correlation ID of the response.
   * @param payload     The setPilot payload.
   */
  private def onSetPilot(inetAddress: InetAddress, id: Option[Int], payload: SetPilotResponsePayload): UIO[Unit] =
    for
      macAddress <- resolve(inetAddress, id)
      now <- clock.millis
      _ <- ZIO.foreachDiscard[Any, Nothing, MacAddress](macAddress) { macAddress =>
        dispatcher.complete(id, macAddress).flatMap {
          case Completion.Answered(answered, updates, _) if updates.nonEmpty && payload.success =>
            store.snapshot.map(_.contains(macAddress)).flatMap { known =>
              ZIO.unless(known)(ZIO.foreachDiscard(updates)(dispatcher.assume(macAddress, inetAddress, _, now))) *>
                store.touch(macAddress, now) *>
                dispatcher.confirm(macAddress, answered, now)
            }
          case Completion.Answered(answered, updates, _) if updates.nonEmpty =>
            store.touch(macAddress, now) *>
              ZIO.logWarning(s"A setPilot request failed: ${updates.mkString(", ")}.") *>
              dispatcher.reject(macAddress, answered)
          case _ if !payload.success =>
            store.touch(macAddress, now) *> dispatcher.recheck(macAddress)
          case _ =>
            store.touch(macAddress, now)
        }
      }
    yield ()

  /**
   * Handles an error response. A failed update is rejected, which reads the device's actual state. A setPilot error
   * that answers no update in flight still reads the device's state, unless a newer update is on its way.
   *
   * @param method      The method that the error pertains to.
   * @param inetAddress The IP address of the device.
   * @param id          The correlation ID of the response.
   * @param error       The error payload.
   */
  private def onError(
    method: String,
    inetAddress: InetAddress,
    id: Option[Int],
    error: ErrorResponsePayload
  ): UIO[Unit] =
    for
      now <- clock.millis
      macAddress <- resolve(inetAddress, id)
      _ <- ZIO.foreachDiscard[Any, Nothing, MacAddress](macAddress) { macAddress =>
        dispatcher.complete(id, macAddress).flatMap {
          case Completion.Answered(answered, updates, _) if updates.nonEmpty =>
            store.touch(macAddress, now) *> dispatcher.reject(macAddress, answered)
          case _ if method == SetPilotMethod =>
            store.touch(macAddress, now) *> dispatcher.recheck(macAddress)
          case _ =>
            store.touch(macAddress, now)
        }
      }
      details = (error.code, error.message) match
        case (Some(code), Some(message)) => s" $code: $message"
        case (Some(code), None) => s" $code."
        case (None, Some(message)) => s": $message"
        case (None, None) => "."
      _ <- ZIO.logWarning(s"Received $method response error$details")
    yield ()

  /**
   * Completes the request a response answers and handles the response, unless it answers a request that is no
   * longer in flight, in which case the device is only marked as seen.
   *
   * @param id         The correlation ID of the response, if any.
   * @param macAddress The MAC address of the device that responded.
   * @param now        The current time.
   * @param f          Handles the response, given the time its information was observed: when the request was
   *                   issued, or now for unsolicited responses.
   */
  private def whenCurrent(id: Option[Int], macAddress: MacAddress, now: Long)(f: Long => UIO[Unit]): UIO[Unit] =
    dispatcher.complete(id, macAddress).flatMap {
      case Completion.Answered(_, _, issuedAt) => f(issuedAt)
      case Completion.Unsolicited => f(now)
      case Completion.Stale => store.touch(macAddress, now)
    }

  /**
   * Interprets a payload as changes, logging and discarding it if it is invalid.
   *
   * @param kind    The kind of payload, for logging.
   * @param changes The effect that interprets the payload.
   * @return The changes if the payload is valid.
   */
  private def interpret[C <: Changes](kind: String)(changes: IO[IllegalArgumentException, C]): UIO[Option[C]] =
    changes.asSome.catchAllCause(ZIO.logWarningCause(s"Unable to interpret $kind changes.", _).as(None))
