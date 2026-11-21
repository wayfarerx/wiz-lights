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
 * @param registrationTtl The time a registration lasts on a device.
 * @param store           The known devices.
 * @param dispatcher      The dispatcher that sends registration requests.
 * @param network         The network service.
 * @param clock           The clock service.
 */
private final class Registrar(
  registrationTtl: Duration,
  store: DeviceStore,
  dispatcher: Dispatcher,
  network: Network,
  clock: Clock
):

  import Registrar.*

  /** How often registrations should be checked, which is twice per registration lifetime. */
  val refreshInterval: Duration = registrationTtl.dividedBy(2)

  /** Registers with every known device that is due for registration. */
  def refreshAll: UIO[Unit] = store.snapshot.flatMap(devices => refresh(devices.keys))

  /** Registers with every known device. */
  def forceAll: UIO[Unit] = store.snapshot.flatMap(devices => force(devices.keys))

  /**
   * Registers with the specified devices that are due for registration.
   *
   * @param targets The MAC addresses of the devices.
   */
  def refresh(targets: Iterable[MacAddress]): UIO[Unit] = register(targets, force = false)

  /**
   * Registers with the specified devices.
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
  private def register(targets: Iterable[MacAddress], force: Boolean): UIO[Unit] = for
    now <- clock.millis
    cutoff = now - (registrationTtl.toMillis * RenewalFraction).toLong
    devices <- store.snapshot
    withLocalhosts <- ZIO.foreach(targets.toList) { target =>
      val inetAddress = devices.get(target).flatMap(_.inetAddress)
      inetAddress.fold(ZIO.none)(network.localhost).map(target -> _)
    }
    due = withLocalhosts.filter { (target, localhost) =>
      force || devices.get(target).forall(_.needsRegistration(cutoff, localhost.map(_._2)))
    }
    _ <- ZIO.foreachDiscard(due.groupMap(_._2)(_._1)) {
      case (Some((localMac, localIp)), targets) =>
        dispatcher.send(targets, RegistrationRequest(localMac, localIp))
      case (None, targets) =>
        ZIO.logWarning(s"Unable to register with ${targets.mkString(", ")}: local host address unavailable.")
    }
  yield ()

/**
 * Constants for registrars.
 */
private object Registrar:

  /**
   * The fraction of the registration lifetime after which a registration is renewed. Checks run every half lifetime,
   * so renewing at a little under half means a registration is always renewed before it expires.
   */
  private val RenewalFraction: Double = 0.45
