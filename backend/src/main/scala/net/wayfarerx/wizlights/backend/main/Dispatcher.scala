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

import zio.{Clock, Duration, UIO, ZIO}
import zio.concurrent.ConcurrentMap

import model.*
import network.*
import protocol.*

/**
 * Sends requests to individual devices and retries them until they are answered.
 *
 * Every request to a device becomes an [[Invocation]] with its own correlation ID and fiber. That fiber sends the
 * request, waits, and sends it again for each entry in `retryWaits`. It stops when [[complete]] or [[cancel]] finishes
 * the invocation, or when the waits run out.
 *
 * @param coalesceWindow    The minimum time between updates sent to the same device.
 * @param burstPacing       The delay between consecutive requests when one request goes to many devices.
 * @param invocationTimeout The time after which an invocation is considered abandoned.
 * @param guardHeadroom     The extra time optimistic state stays guarded after the last attempt is due an answer.
 * @param retryWaits        The time to wait after each attempt; there is one attempt after every wait except the last.
 * @param store             The known devices.
 * @param network           The network service.
 * @param clock             The clock service.
 * @param invocations       The invocations in flight by correlation ID.
 * @param lastSent          The time an update was last sent to each device.
 */
private final class Dispatcher private(
  coalesceWindow: Duration,
  burstPacing: Duration,
  invocationTimeout: Duration,
  guardHeadroom: Duration,
  retryWaits: List[Duration],
  store: Devices,
  network: Network,
  clock: Clock,
  invocations: ConcurrentMap[Int, Invocation],
  lastSent: ConcurrentMap[MacAddress, Long]
):

  /** How long optimistic state is guarded: until every attempt has had its chance to be answered, plus headroom. */
  private val guardMillis: Long = retryWaits.map(_.toMillis).sum + guardHeadroom.toMillis

  /**
   * Sends a request that does not carry an update, replacing any in-flight request with the same method.
   * Requests to several devices are paced so they do not arrive as one burst.
   *
   * @param targets The MAC addresses of the devices to send to.
   * @param request The request to send.
   */
  def send(targets: Iterable[MacAddress], request: Request): UIO[Unit] = for
    now <- clock.millis
    _ <- cancel(targets.toSet, _.method == request.method)
    _ <- start(targets, request, None, now)
  yield ()

  /**
   * Sends an update, replacing every in-flight request to the same devices. The update is applied to the known
   * devices right away and guarded, so the light does not flicker back while the devices catch up.
   *
   * @param targets The MAC addresses of the devices to update.
   * @param update  The update to send.
   */
  def sendUpdate(targets: Iterable[MacAddress], update: Update): UIO[Unit] = for
    now <- clock.millis
    addresses <- store.inetAddressesOf(targets)
    _ <- cancel(targets.toSet)
    _ <- ZIO.foreachParDiscard(addresses)((target, inetAddress) => assume(target, inetAddress, update, now))
    _ <- start(targets, SetPilotRequest.from(update), Some(update), now)
  yield ()

  /**
   * Applies an update to a device optimistically and guards it against conflicting reports.
   *
   * @param target      The MAC address of the device.
   * @param inetAddress The IP address of the device.
   * @param update      The update to apply.
   * @param now         The current time.
   */
  def assume(target: MacAddress, inetAddress: InetAddress, update: Update, now: Long): UIO[Unit] =
    store.merge(inetAddress, Changes.Updates(target, now, update, guardMillis), Some(Source.Udp)).unit

  /**
   * Drops the optimistic guard of a device and reads its actual state.
   *
   * @param target The MAC address of the device.
   */
  def reconcile(target: MacAddress): UIO[Unit] =
    store.clearAuthoritative(target) *> send(target :: Nil, GetPilotRequest())

  /**
   * Cancels the in-flight invocations for the specified devices.
   *
   * @param targets The MAC addresses of the devices.
   * @param filter  Selects which of the devices' invocations to cancel.
   */
  def cancel(targets: Set[MacAddress], filter: Invocation => Boolean = _ => true): UIO[Unit] = for
    inFlight <- invocations.toList
    _ <- ZIO.foreachDiscard(inFlight) { (id, invocation) =>
      ZIO.when(targets(invocation.target) && filter(invocation))(invocation.cancel *> invocations.remove(id))
    }
  yield ()

  /**
   * Completes the invocation that a response from a device answers.
   *
   * @param id         The correlation ID of the response, if any.
   * @param macAddress The MAC address of the device that responded.
   * @return How the response relates to the invocations in flight.
   */
  def complete(id: Option[Int], macAddress: MacAddress): UIO[Completion] = id match
    case None => ZIO.succeed(Completion.Unsolicited)
    case Some(id) =>
      invocations.get(id).flatMap {
        case None => ZIO.succeed(Completion.Stale)
        case Some(invocation) =>
          invocation.complete(macAddress).flatMap {
            case true => invocations.remove(id).as(Completion.Answered(invocation.update, invocation.issuedAt))
            case false => ZIO.succeed(Completion.Stale)
          }
      }

  /**
   * Returns the target of the in-flight invocation with the specified correlation ID.
   *
   * @param id The correlation ID.
   */
  def targetOf(id: Int): UIO[Option[MacAddress]] =
    invocations.get(id).flatMap {
      case Some(invocation) => invocation.isActive.map(Option.when(_)(invocation.target))
      case None => ZIO.none
    }

  /**
   * Cancels invocations that have been in flight for too long.
   *
   * @param now The current time.
   */
  def expireStale(now: Long): UIO[Unit] = for
    inFlight <- invocations.toList
    _ <- ZIO.foreachDiscard(inFlight) { (id, invocation) =>
      ZIO.when(invocation.issuedAt < now - invocationTimeout.toMillis)(invocation.cancel *> invocations.remove(id))
    }
  yield ()

  /**
   * Forgets the update history of a device that is no longer known.
   *
   * @param target The MAC address of the device.
   */
  def forget(target: MacAddress): UIO[Unit] =
    lastSent.remove(target).unit

  /**
   * Creates an invocation per target and forks the fiber that sends it.
   *
   * @param targets The MAC addresses of the devices to send to.
   * @param request The request to send.
   * @param update  The update the request carries, if any.
   * @param now     The current time.
   */
  private def start(targets: Iterable[MacAddress], request: Request, update: Option[Update], now: Long): UIO[Unit] =
    ZIO.foreachDiscard(targets.zipWithIndex) { (target, index) =>
      val pacing = if update.isEmpty then burstPacing.toMillis * index else 0L
      for
        invocation <- Invocation.make(target, now, request.method, update)
        _ <- invocations.put(invocation.id, invocation)
        sending = ZIO.when(pacing > 0)(ZIO.sleep(Duration.fromMillis(pacing))) *>
          coalesce(invocation) *>
          transmit(invocation, request.withId(Some(invocation.id)), retryWaits)
        fiber <- sending.fork
        _ <- invocation.attach(fiber)
      yield ()
    }

  /**
   * Holds an update back until the coalescing window since the device's previous update has passed. A newer update
   * that arrives in the meantime cancels this one, so rapid updates reach the device at a limited rate.
   *
   * @param invocation The invocation to hold back.
   */
  private def coalesce(invocation: Invocation): UIO[Unit] =
    ZIO.when(invocation.hasUpdate) {
      for
        now <- clock.millis
        previous <- lastSent.get(invocation.target)
        wait = previous.fold(0L)(previous => Math.max(0L, coalesceWindow.toMillis - (now - previous)))
        _ <- ZIO.when(wait > 0)(ZIO.sleep(Duration.fromMillis(wait)))
        sentAt <- clock.millis
        _ <- lastSent.put(invocation.target, sentAt)
      yield ()
    }.unit

  /**
   * Sends a request once per remaining wait, waiting after each attempt, until the invocation finishes or times out.
   *
   * @param invocation The invocation being sent.
   * @param request    The request to send.
   * @param waits      The time to wait after each remaining attempt.
   */
  private def transmit(invocation: Invocation, request: Request, waits: List[Duration]): UIO[Unit] =
    invocation.isActive.flatMap {
      case false => invocations.remove(invocation.id).unit
      case true =>
        waits match
          case Nil => timeOut(invocation, request)
          case wait :: remaining =>
            store.inetAddressOf(invocation.target).flatMap {
              case Some(inetAddress) =>
                network.publish(Outgoing.Send(Set(inetAddress), request)) *>
                  ZIO.sleep(wait) *>
                  transmit(invocation, request, remaining)
              case None =>
                network.publish(Outgoing.Broadcast(GetPilotRequest())) *>
                  ZIO.logWarning(s"Unable to resolve IP address for ${invocation.target}; broadcasting discovery.") *>
                  invocations.remove(invocation.id).unit
            }
    }

  /**
   * Gives up on an unanswered invocation. An unanswered update is reconciled with the device's actual state, and an
   * unanswered state read marks the device unreachable.
   *
   * @param invocation The invocation that timed out.
   * @param request    The request that went unanswered.
   */
  private def timeOut(invocation: Invocation, request: Request): UIO[Unit] = for
    _ <- invocations.remove(invocation.id)
    _ <- ZIO.logWarning(s"Request timed out for ${invocation.target}: $request.")
    _ <-
      if invocation.hasUpdate then reconcile(invocation.target)
      else store.disconnect(invocation.target).when(request.method == GetPilotMethod)
  yield ()

/**
 * Factory for dispatchers.
 */
private object Dispatcher:

  /**
   * Creates a dispatcher.
   *
   * @param coalesceWindow    The minimum time between updates sent to the same device.
   * @param burstPacing       The delay between consecutive requests when one request goes to many devices.
   * @param invocationTimeout The time after which an invocation is considered abandoned.
   * @param guardHeadroom     The extra time optimistic state stays guarded after the last attempt is due an answer.
   * @param responseTimeout   The time to wait for an answer after the only attempt when there are no retry backoffs.
   * @param retryBackoffs     The time to wait before each retry. After the final retry, the last backoff is waited
   *                          again to give it time to be answered.
   * @param store             The known devices.
   * @param network           The network service.
   * @param clock             The clock service.
   * @return A new dispatcher.
   */
  def make(
    coalesceWindow: Duration,
    burstPacing: Duration,
    invocationTimeout: Duration,
    guardHeadroom: Duration,
    responseTimeout: Duration,
    retryBackoffs: List[Duration],
    store: Devices,
    network: Network,
    clock: Clock
  ): UIO[Dispatcher] = for
    invocations <- ConcurrentMap.make[Int, Invocation]()
    lastSent <- ConcurrentMap.make[MacAddress, Long]()
  yield Dispatcher(
    coalesceWindow,
    burstPacing,
    invocationTimeout,
    guardHeadroom,
    retryBackoffs :+ responseTimeout,
    store,
    network,
    clock,
    invocations,
    lastSent
  )
