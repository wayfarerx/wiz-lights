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
 * Responses are grouped by the device they came from, so each device's responses are handled one at a time, in order.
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

  /** Handles incoming responses in the background until the scope closes. */
  def run: URIO[Scope, Unit] =
    network.subscribe.flatMap { stream =>
      stream
        .mapZIO(message => deviceOf(message).map(_ -> message))
        .groupByKey(_._1, 16)((_, group) => group.mapZIO((_, message) => handle(message)), buffer = 256)
        .runDrain
        .forkScoped
        .unit
    }

  /**
   * Identifies the device that sent a response: by the MAC address it reports, else by the request it answers,
   * else by its IP address.
   *
   * @param message The incoming message.
   * @return The MAC address of the device if known, otherwise its IP address.
   */
  private def deviceOf(message: Incoming): UIO[Either[MacAddress, InetAddress]] =
    val reported = message.response match
      case FirstBeatResponse(Right(payload), _) => MacAddress.from(payload.mac).toOption
      case GetPilotResponse(Right(payload), _) => MacAddress.from(payload.mac).toOption
      case GetSystemConfigResponse(Right(payload), _) => MacAddress.from(payload.mac).toOption
      case SyncPilotResponse(Right(payload), _) => MacAddress.from(payload.mac).toOption
      case _ => None
    reported match
      case Some(macAddress) => ZIO.left(macAddress)
      case None => resolve(message.address, message.response.id).map(_.toLeft(message.address))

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
   * registered with again and its state and settings are read.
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
                _ <- ZIO.when(state.status.isEmpty)(dispatcher.send(target, GetPilotRequest()))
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
                _ <- ZIO.when(state.settingsStale(now, settingsMaxAge.toMillis)) {
                  dispatcher.send(target, GetSystemConfigRequest())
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
   * supersedes any update that this controller still has in flight.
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
          _ <- ZIO.when(changes.source.exists(_ != Source.Udp))(dispatcher.cancel(target.toSet, _.hasUpdate))
          state <- store.merge(inetAddress, changes, changes.source)
          _ <- ZIO.when(state.settingsStale(now, settingsMaxAge.toMillis)) {
            dispatcher.send(target, GetSystemConfigRequest())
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
   * Handles a device's answer to an update. Either way, the device's actual state is read to replace the
   * optimistic one.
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
          case Completion.Answered(Some(update), _) if payload.success =>
            store.snapshot.map(_.get(macAddress)).flatMap {
              case Some(_) => store.touch(macAddress, now) *> dispatcher.reconcile(macAddress)
              case None => dispatcher.assume(macAddress, inetAddress, update, now)
            }
          case Completion.Answered(Some(update), _) =>
            store.touch(macAddress, now) *>
              ZIO.logWarning(s"A setPilot request failed: $update.") *>
              dispatcher.reconcile(macAddress)
          case _ =>
            store.touch(macAddress, now)
        }
      }
    yield ()

  /**
   * Handles an error response. A failed update is reconciled with the device's actual state.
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
        dispatcher.complete(id, macAddress) *>
          store.touch(macAddress, now) *>
          ZIO.when(method == SetPilotMethod)(dispatcher.reconcile(macAddress))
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
      case Completion.Answered(_, issuedAt) => f(issuedAt)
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
