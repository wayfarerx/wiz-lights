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

import scala.collection.immutable.VectorMap

import zio.{Chunk, Queue, Ref, Scope, UIO, URIO, ZIO}
import zio.stream.{UStream, ZStream}

import model.*

import Devices.Mailbox

/**
 * The known devices, together with the stream of light events their changes produce.
 *
 * Every change to a device's light is published from here, so callers never publish events themselves. Events are
 * published while the devices are locked, so subscribers see them in the order the changes were made. No two devices
 * share an IP address: a device that reports an address takes it from any other device that had it.
 *
 * @param devices     The reference to the states of known devices by MAC address.
 * @param subscribers The reference to the mailboxes of active subscribers.
 */
private final class Devices private(
  devices: Ref.Synchronized[Map[MacAddress, State]],
  subscribers: Ref[Set[Mailbox]]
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

  /**
   * Returns true if the device with the specified MAC address has pushed a change since the specified time.
   *
   * @param macAddress The MAC address of the device.
   * @param since      The time after which to look for a push.
   */
  def pushedSince(macAddress: MacAddress, since: Long): UIO[Boolean] =
    devices.get.map(_.get(macAddress).flatMap(_.pushedAt).exists(_ > since))

  /**
   * Returns a stream of every known light followed by every later light event.
   *
   * A subscriber that falls behind does not lose track of any light: the events it has not taken yet are conflated to
   * the latest one per light, so it always catches up to the current state, and holds at most one event per device.
   */
  def subscribe: URIO[Scope, UStream[(Light, Option[Source])]] = for
    mailbox <- Mailbox.make
    _ <- ZIO.acquireRelease {
      devices.modifyZIO { current =>
        val initial = current.values.map(_.toLight).toList.sorted.map(_ -> Option.empty[Source])
        (ZIO.foreachDiscard(initial)(mailbox.offer) *> subscribers.update(_ + mailbox)).as(() -> current)
      }
    }(_ => subscribers.update(_ - mailbox))
  yield mailbox.stream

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
  ): UIO[State] =
    devices.modifyZIO { current =>
      val before = current.getOrElse(changes.macAddress, State(changes.macAddress))
      val after = before.merge(inetAddress, changes)
      val others = after.inetAddress.filter { newIp =>
        current.exists((macAddress, state) => macAddress != changes.macAddress && state.inetAddress.contains(newIp))
      }.fold(current) { newIp =>
        current.view.mapValues { state =>
          if state.macAddress != changes.macAddress && state.inetAddress.contains(newIp) then
            state.copy(inetAddress = None)
          else state
        }.toMap
      }
      val light = after.toLight
      ZIO.when(publish && light != before.toLight)(this.publish(light -> source))
        .as(after -> others.updated(changes.macAddress, after))
    }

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
      _.copy(
        registration = None,
        registeredIp = None,
        registeredLocalIp = None,
        pushedAt = None,
        authoritativeUntil = None
      )
    }))

  /**
   * Marks a device unreachable.
   *
   * @param macAddress The MAC address of the device.
   */
  def disconnect(macAddress: MacAddress): UIO[Unit] =
    devices.modifyZIO { current =>
      current.get(macAddress) match
        case Some(state) if state.state.isDefined =>
          val disconnected = state.copy(state = None, authoritativeUntil = None)
          publish(disconnected.toLight -> None).as(() -> current.updated(macAddress, disconnected))
        case Some(state) =>
          ZIO.succeed(() -> current.updated(macAddress, state.copy(authoritativeUntil = None)))
        case None =>
          ZIO.succeed(() -> current)
    }

  /**
   * Marks every device that has not been heard from since the cutoff unreachable.
   *
   * @param cutoff The time before which a silent device is considered unreachable.
   */
  def disconnectInactive(cutoff: Long): UIO[Unit] =
    devices.modifyZIO { current =>
      val disconnected = List.newBuilder[State]
      val updated = current.view.mapValues { state =>
        if state.state.isDefined && state.lastSeen.fold(false)(_ < cutoff) then
          val inactive = state.copy(state = None, authoritativeUntil = None)
          disconnected += inactive
          inactive
        else state
      }.toMap
      ZIO.foreachDiscard(disconnected.result())(state => publish(state.toLight -> None)).as(() -> updated)
    }

  /**
   * Forgets every device that has not been heard from since the cutoff.
   *
   * @param cutoff The time before which a silent device is forgotten.
   * @return The MAC addresses of the forgotten devices.
   */
  def purge(cutoff: Long): UIO[List[MacAddress]] =
    devices.modifyZIO { current =>
      val (surviving, expired) = current.partition((_, state) => state.lastSeen.fold(false)(_ >= cutoff))
      val removed = expired.keys.toList
      ZIO.foreachDiscard(removed)(macAddress => publish(Light(macAddress, None, None) -> None)).as(removed -> surviving)
    }

  /**
   * Publishes a light event to every subscriber. Only call this while the devices are locked.
   *
   * @param event The light event to publish.
   */
  private def publish(event: (Light, Option[Source])): UIO[Unit] =
    subscribers.get.flatMap(ZIO.foreachDiscard(_)(_.offer(event)))

/**
 * Factory for known devices.
 */
private object Devices:

  /** Creates an empty set of known devices. */
  def make: UIO[Devices] = for
    devices <- Ref.Synchronized.make(Map.empty[MacAddress, State])
    subscribers <- Ref.make(Set.empty[Mailbox])
  yield Devices(devices, subscribers)

  /**
   * The light events a subscriber has not taken yet, conflated to the latest event per light.
   *
   * @param pending The reference to the pending events by MAC address, in the order their lights first changed.
   * @param signal  The queue that signals that events are pending.
   */
  final class Mailbox private(
    pending: Ref[VectorMap[MacAddress, (Light, Option[Source])]],
    signal: Queue[Unit]
  ):

    /**
     * Adds an event, replacing any pending event for the same light.
     *
     * @param event The light event to add.
     */
    def offer(event: (Light, Option[Source])): UIO[Unit] =
      pending.update(_.updated(event._1.macAddress, event)) *> signal.offer(()).unit

    /** The stream of pending events, which waits for more whenever none are pending. */
    def stream: UStream[(Light, Option[Source])] =
      ZStream.repeatZIOChunk {
        (signal.take *> pending.getAndSet(VectorMap.empty))
          .repeatUntil(_.nonEmpty)
          .map(events => Chunk.fromIterable(events.values))
      }

  /**
   * Factory for mailboxes.
   */
  object Mailbox:

    /** Creates an empty mailbox. */
    def make: UIO[Mailbox] = for
      pending <- Ref.make(VectorMap.empty[MacAddress, (Light, Option[Source])])
      signal <- Queue.sliding[Unit](1)
    yield Mailbox(pending, signal)
