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
 * Every change to a device's light is published from here, so callers never publish events themselves.
 *
 * @param devices The reference to the index of known devices.
 * @param events  The hub of light events.
 */
private final class DeviceStore private(
  devices: Ref.Synchronized[Devices],
  events: Hub[(Light, Option[Source])]
):

  /** Returns the current index of known devices. */
  def snapshot: UIO[Devices] = devices.get

  /**
   * Returns the MAC address of the device at the specified IP address if known.
   *
   * @param inetAddress The IP address of the device.
   */
  def macAddressOf(inetAddress: InetAddress): UIO[Option[MacAddress]] =
    devices.get.map(_.get(inetAddress))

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
    devices.get.map(_.lookup(macAddresses))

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
    (before, after) <- devices.modify(_.applyChanges(inetAddress, changes))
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
    devices.update(_.touch(macAddress, now))

  /**
   * Clears the optimistic update guard of a device, so its next report is believed.
   *
   * @param macAddress The MAC address of the device.
   */
  def clearAuthoritative(macAddress: MacAddress): UIO[Unit] =
    devices.update(_.clearAuthoritative(macAddress))

  /**
   * Forgets the registration and optimistic update guard of a device that has restarted.
   *
   * @param macAddress The MAC address of the device.
   */
  def reset(macAddress: MacAddress): UIO[Unit] =
    devices.update(_.unregister(macAddress).clearAuthoritative(macAddress))

  /**
   * Marks a device unreachable.
   *
   * @param macAddress The MAC address of the device.
   */
  def disconnect(macAddress: MacAddress): UIO[Unit] =
    devices.modify(_.disconnect(macAddress)).flatMap(ZIO.foreachDiscard(_)(publish))

  /**
   * Marks every device that has not been heard from since the cutoff unreachable.
   *
   * @param cutoff The time before which a silent device is considered unreachable.
   */
  def disconnectInactive(cutoff: Long): UIO[Unit] =
    devices.modify(_.disconnectInactive(cutoff)).flatMap(ZIO.foreachDiscard(_)(publish))

  /**
   * Forgets every device that has not been heard from since the cutoff.
   *
   * @param cutoff The time before which a silent device is forgotten.
   * @return The MAC addresses of the forgotten devices.
   */
  def purge(cutoff: Long): UIO[List[MacAddress]] = for
    removed <- devices.modify(_.purge(cutoff)).map(_.map(_.macAddress))
    _ <- ZIO.foreachDiscard(removed)(macAddress => events.publish(Light(macAddress, None, None) -> None))
  yield removed

  /** Publishes the light of a device without a source. */
  private def publish(state: State): UIO[Unit] =
    events.publish(state.toLight -> None).unit

/**
 * Factory for device stores.
 */
private object DeviceStore:

  /** Creates an empty device store. */
  def make: UIO[DeviceStore] = for
    devices <- Ref.Synchronized.make(Devices())
    events <- Hub.unbounded[(Light, Option[Source])]
  yield DeviceStore(devices, events)
