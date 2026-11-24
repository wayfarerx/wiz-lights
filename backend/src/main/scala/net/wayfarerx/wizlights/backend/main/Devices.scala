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

import zio.{Hub, Ref, Scope, UIO, URIO, ZIO}
import zio.stream.{UStream, ZStream}

import model.*

/**
 * The known devices, together with the stream of light events their changes produce.
 *
 * Every change to a device's light is published from here, so callers never publish events themselves. No two
 * devices share an IP address: a device that reports an address takes it from any other device that had it.
 *
 * @param devices The reference to the states of known devices by MAC address.
 * @param events  The hub of light events.
 */
private final class Devices private(
  devices: Ref.Synchronized[Map[MacAddress, State]],
  events: Hub[(Light, Option[Source])]
):

  /** Returns the current states of known devices by MAC address. */
  def snapshot: UIO[Map[MacAddress, State]] = devices.get

  /**
   * Returns the MAC address of the device at the specified IP address if known.
   *
   * @param inetAddress The IP address of the device.
   */
  def macAddressOf(inetAddress: InetAddress): UIO[Option[MacAddress]] =
    devices.get.map(_.values.find(_.inetAddress.contains(inetAddress)).map(_.macAddress))

  /**
   * Returns the IP address of the device with the specified MAC address if known.
   *
   * @param macAddress The MAC address of the device.
   */
  def inetAddressOf(macAddress: MacAddress): UIO[Option[InetAddress]] =
    devices.get.map(_.get(macAddress).flatMap(_.inetAddress))

  /**
   * Returns the IP addresses of the devices with the specified MAC addresses, skipping any that are unknown.
   *
   * @param macAddresses The MAC addresses of the devices.
   */
  def inetAddressesOf(macAddresses: Iterable[MacAddress]): UIO[Map[MacAddress, InetAddress]] =
    devices.get.map { current =>
      macAddresses.flatMap(macAddress => current.get(macAddress).flatMap(_.inetAddress).map(macAddress -> _)).toMap
    }

  /** Returns a stream of every known light followed by every later light event. */
  def subscribe: URIO[Scope, UStream[(Light, Option[Source])]] = for
    updates <- ZStream.fromHubScoped(events)
    current <- devices.get
    initial = current.values.map(_.toLight).toList.sorted.map(_ -> Option.empty[Source])
  yield ZStream.fromIterable(initial) ++ updates

  /**
   * Merges changes into a device and publishes its light if that changed.
   *
   * @param inetAddress The IP address the changes came from.
   * @param changes     The changes to merge.
   * @param source      The source to publish the light event with.
   * @param publish     False to suppress the light event.
   * @return The new state of the device.
   */
  def merge(
    inetAddress: InetAddress,
    changes: Changes,
    source: Option[Source] = None,
    publish: Boolean = true
  ): UIO[State] = for
    (before, after) <- devices.modify { current =>
      val before = current.getOrElse(changes.macAddress, State(changes.macAddress))
      val after = before.merge(inetAddress, changes)
      val others = after.inetAddress.fold(current) { newIp =>
        current.view.mapValues { state =>
          if state.macAddress != changes.macAddress && state.inetAddress.contains(newIp) then
            state.copy(inetAddress = None)
          else state
        }.toMap
      }
      (before -> after, others.updated(changes.macAddress, after))
    }
    light = after.toLight
    _ <- ZIO.when(publish && light != before.toLight)(events.publish(light -> source))
  yield after

  /**
   * Records that a device was heard from.
   *
   * @param macAddress The MAC address of the device.
   * @param now        The current time.
   */
  def touch(macAddress: MacAddress, now: Long): UIO[Unit] =
    devices.update(_.updatedWith(macAddress)(_.map { state =>
      state.copy(lastSeen = Some(state.lastSeen.fold(now)(Math.max(_, now))))
    }))

  /**
   * Clears the optimistic update guard of a device, so its next report is believed.
   *
   * @param macAddress The MAC address of the device.
   */
  def clearAuthoritative(macAddress: MacAddress): UIO[Unit] =
    devices.update(_.updatedWith(macAddress)(_.map(_.copy(authoritativeUntil = None))))

  /**
   * Forgets the registration and optimistic update guard of a device that has restarted.
   *
   * @param macAddress The MAC address of the device.
   */
  def reset(macAddress: MacAddress): UIO[Unit] =
    devices.update(_.updatedWith(macAddress)(_.map {
      _.copy(registration = None, registeredIp = None, registeredLocalIp = None, authoritativeUntil = None)
    }))

  /**
   * Marks a device unreachable.
   *
   * @param macAddress The MAC address of the device.
   */
  def disconnect(macAddress: MacAddress): UIO[Unit] =
    devices.modify { current =>
      current.get(macAddress) match
        case Some(state) if state.state.isDefined =>
          val disconnected = state.copy(state = None, authoritativeUntil = None)
          (Some(disconnected), current.updated(macAddress, disconnected))
        case Some(state) =>
          (None, current.updated(macAddress, state.copy(authoritativeUntil = None)))
        case None =>
          (None, current)
    }.flatMap(ZIO.foreachDiscard(_)(publish))

  /**
   * Marks every device that has not been heard from since the cutoff unreachable.
   *
   * @param cutoff The time before which a silent device is considered unreachable.
   */
  def disconnectInactive(cutoff: Long): UIO[Unit] =
    devices.modify { current =>
      val disconnected = List.newBuilder[State]
      val updated = current.view.mapValues { state =>
        if state.state.isDefined && state.lastSeen.fold(false)(_ < cutoff) then
          val inactive = state.copy(state = None, authoritativeUntil = None)
          disconnected += inactive
          inactive
        else state
      }.toMap
      (disconnected.result(), updated)
    }.flatMap(ZIO.foreachDiscard(_)(publish))

  /**
   * Forgets every device that has not been heard from since the cutoff.
   *
   * @param cutoff The time before which a silent device is forgotten.
   * @return The MAC addresses of the forgotten devices.
   */
  def purge(cutoff: Long): UIO[List[MacAddress]] = for
    removed <- devices.modify { current =>
      val (surviving, expired) = current.partition((_, state) => state.lastSeen.fold(false)(_ >= cutoff))
      (expired.keys.toList, surviving)
    }
    _ <- ZIO.foreachDiscard(removed)(macAddress => events.publish(Light(macAddress, None, None) -> None))
  yield removed

  /** Publishes the light of a device without a source. */
  private def publish(state: State): UIO[Unit] =
    events.publish(state.toLight -> None).unit

/**
 * Factory for known devices.
 */
private object Devices:

  /** Creates an empty set of known devices. */
  def make: UIO[Devices] = for
    devices <- Ref.Synchronized.make(Map.empty[MacAddress, State])
    events <- Hub.unbounded[(Light, Option[Source])]
  yield Devices(devices, events)
