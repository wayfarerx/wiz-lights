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

import zio.{Clock, Duration, UIO, ZIO}

import model.*
import network.*
import protocol.*

/**
 * Keeps this controller registered with devices, so they push their state changes to it.
 *
 * A registration is renewed when it ages, when either end of it moves, and when a registered device stops pushing,
 * since that means the device has forgotten it no matter how recently it was made.
 *
 * @param registrationTtl The time a registration lasts on a device.
 * @param pushTimeout     The time without a push from a registered device after which it is registered with again.
 * @param renewalFraction The fraction of the registration TTL after which a registration is renewed.
 * @param store           The known devices.
 * @param dispatcher      The dispatcher that sends registration requests.
 * @param network         The network service.
 * @param clock           The clock service.
 */
private final class Registrar(
  registrationTtl: Duration,
  pushTimeout: Duration,
  renewalFraction: Double,
  store: Devices,
  dispatcher: Dispatcher,
  network: Network,
  clock: Clock
):

  /** How often registrations should be checked: twice per registration lifetime and twice per push timeout. */
  val refreshInterval: Duration = Duration.fromMillis(Math.min(registrationTtl.toMillis, pushTimeout.toMillis)).dividedBy(2)

  /** Registers with every known device that is due for registration. */
  def refreshAll: UIO[Unit] = store.snapshot.flatMap(devices => refresh(devices.keys))

  /** Registers with every known device. */
  def forceAll: UIO[Unit] = store.snapshot.flatMap(devices => force(devices.keys))

  /**
   * Asks every device this controller is registered with to stop pushing to it. Each request is sent once, without
   * waiting for an answer, since this runs while the controller shuts down.
   */
  def deregisterAll: UIO[Unit] =
    for
      devices <- store.snapshot
      registered = devices.values.filter(_.registration.isDefined).flatMap(_.inetAddress).toList
      withLocalhosts <- ZIO.foreach(registered)(inetAddress => network.localhost(inetAddress).map(inetAddress -> _))
      _ <- ZIO.foreachDiscard(withLocalhosts.collect { case (target, Some(localhost)) => localhost -> target }
        .groupMap(_._1)(_._2)) { case ((localMac, localIp), targets) =>
        network.publish(Outgoing.Send(targets.toSet, RegistrationRequest(localMac, localIp, register = false)))
      }
    yield ()

  /**
   * Registers with the specified devices that are due for registration, unless a registration is already in flight.
   *
   * @param targets The MAC addresses of the devices.
   */
  def refresh(targets: Iterable[MacAddress]): UIO[Unit] = register(targets, force = false)

  /**
   * Registers with the specified devices, replacing any registration in flight.
   *
   * @param targets The MAC addresses of the devices.
   */
  def force(targets: Iterable[MacAddress]): UIO[Unit] = register(targets, force = true)

  /**
   * Registers with the specified devices, using the local interface that reaches each one.
   *
   * @param targets The MAC addresses of the devices.
   * @param force   True to register even with devices that are not due.
   */
  private def register(targets: Iterable[MacAddress], force: Boolean): UIO[Unit] =
    for
      now <- clock.millis
      cutoff = now - (registrationTtl.toMillis * renewalFraction).toLong
      silenceCutoff = now - pushTimeout.toMillis
      devices <- store.snapshot
      withLocalhosts <- ZIO.foreach(targets.toList) { target =>
        val inetAddress = devices.get(target).flatMap(_.inetAddress)
        inetAddress.fold(ZIO.none)(network.localhost).map(target -> _)
      }
      due = withLocalhosts.filter { (target, localhost) =>
        force || devices.get(target).forall(_.needsRegistration(cutoff, silenceCutoff, localhost.map(_._2)))
      }
      _ <- ZIO.foreachDiscard(due.groupMap(_._2)(_._1)) {
        case (Some((localMac, localIp)), targets) =>
          val request = RegistrationRequest(localMac, localIp)
          if force then dispatcher.send(targets, request) else dispatcher.ensure(targets, request)
        case (None, targets) =>
          ZIO.logWarning(s"Unable to register with ${targets.mkString(", ")}: local host address unavailable.")
      }
    yield ()
