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

import zio.{Clock, Duration, Ref, Scope, UIO, URIO, ZIO}
import zio.concurrent.ConcurrentMap

import model.*
import network.*
import protocol.*

import Dispatcher.Delivery

/**
 * Sends requests to individual devices and retries them until they are answered.
 *
 * Every request to a device becomes an [[Invocation]] with its own correlation ID and fiber. That fiber sends the
 * request, waits, and sends it again for each entry in `retryWaits`. It stops when [[complete]] or [[cancel]] finishes
 * the invocation, or when the waits run out.
 *
 * Updates are also tracked per device as a [[Delivery]] until the device acknowledges them. A new update is combined
 * with the ones the device has not acknowledged yet, so replacing an update in flight never loses part of it. An
 * update that times out is parked, and [[redeliver]] sends it once more when the device is next heard from. Updates
 * that a device turns itself off after are held, so turning it back on soon after applies them. A delivery ends when
 * it is acknowledged, rejected, superseded by a change made elsewhere, redelivered and timed out again, or older than
 * `invocationTimeout`.
 *
 * Each device's delivery is kept in its own synchronized reference, which also serves as the device's lock. Every
 * change to a device's delivery and to its update invocations happens while that lock is held, so concurrent updates
 * to a device are applied in order and only one of them is ever in flight. No operation holds two locks at once.
 *
 * @param coalesceWindow    The minimum time between updates sent to the same device.
 * @param burstPacing       The delay between consecutive requests when one request goes to many devices.
 * @param invocationTimeout The time after which an invocation or an undelivered update is abandoned.
 * @param guardHeadroom     The extra time optimistic state stays guarded after the last attempt is due an answer,
 *                          and the time an acknowledged update waits for a push before its state is read.
 * @param retryWaits        The time to wait after each attempt; there is one attempt after every wait except the last.
 * @param store             The known devices.
 * @param network           The network service.
 * @param clock             The clock service.
 * @param scope             The scope that invocation fibers run in, so they outlive their callers.
 * @param invocations       The invocations in flight by correlation ID.
 * @param deliveries        The lock and undelivered updates of each device that has been updated, by MAC address.
 *                          Entries are never removed, so no two fibers can ever lock different references for the
 *                          same device.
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
  scope: Scope,
  invocations: ConcurrentMap[Int, Invocation],
  deliveries: ConcurrentMap[MacAddress, Ref.Synchronized[Option[Delivery]]],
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
    targetSet = targets.toSet
    _ <- cancelled { invocation =>
      targetSet(invocation.target) && !invocation.hasUpdate && invocation.method == request.method
    }
    _ <- start(targets, request, Nil, now)
  yield ()

  /**
   * Sends a request that does not carry an update to the devices that do not already have one with the same method
   * in flight. Requests prompted by incoming traffic use this, so a steady stream of responses joins the request in
   * flight instead of restarting it.
   *
   * @param targets The MAC addresses of the devices to send to.
   * @param request The request to send.
   */
  def ensure(targets: Iterable[MacAddress], request: Request): UIO[Unit] = for
    now <- clock.millis
    busy <- active(_.method == request.method)
    _ <- start(targets.filterNot(busy), request, Nil, now)
  yield ()

  /**
   * Sends an update, combined with any updates the devices have not acknowledged yet. It replaces the updates and
   * state reads in flight to the same devices, which it makes obsolete. Other requests, such as registrations, are
   * left alone. The update is applied to the known devices right away and guarded, so the light does not flicker back
   * while the devices catch up.
   *
   * @param targets The MAC addresses of the devices to update.
   * @param update  The update to send.
   */
  def sendUpdate(targets: Iterable[MacAddress], update: Update): UIO[Unit] =
    ZIO.foreachDiscard(targets.toSet) { target =>
      withDelivery(target) { current =>
        for
          now <- clock.millis
          _ <- cancelled { invocation =>
            invocation.target == target && (invocation.hasUpdate || invocation.method == GetPilotMethod)
          }
          earlier = current.filterNot(expired(_, now))
          updates = Dispatcher.compact(earlier.fold(Nil)(_.updates), update)
          resumed = earlier.exists(_.stage == Delivery.Stage.Held)
          id <- deliver(target, updates, if resumed then updates else update :: Nil, now)
        yield Some(Delivery(updates, now, Delivery.Stage.Sending(id), redelivered = false))
      }
    }

  /**
   * Sends a device's parked updates once more, unless they are too old to apply. Held updates are kept for the next
   * update, unless the device reports that it is on, which means it was turned on somewhere else.
   *
   * @param target The MAC address of the device.
   */
  def redeliver(target: MacAddress): UIO[Unit] =
    deliveries.get(target).flatMap(ZIO.foreachDiscard(_) { delivery =>
      delivery.get.flatMap { pending =>
        ZIO.when(pending.exists(!_.stage.isInstanceOf[Delivery.Stage.Sending])) {
          delivery.updateZIO {
            case Some(current) if current.stage == Delivery.Stage.Parked =>
              clock.millis.flatMap { now =>
                if expired(current, now) then ZIO.none
                else
                  deliver(target, current.updates, current.updates, now).map { id =>
                    Some(current.copy(stage = Delivery.Stage.Sending(id), redelivered = true))
                  }
              }
            case Some(current) if current.stage == Delivery.Stage.Held =>
              store.snapshot.map(_.get(target).flatMap(_.state)).map {
                case Some(true) => None
                case _ => Some(current)
              }
            case other => ZIO.succeed(other)
          }
        }
      }
    })

  /**
   * Drops a device's undelivered updates and cancels the ones in flight, because a change made somewhere other than
   * this controller supersedes them.
   *
   * @param target The MAC address of the device.
   */
  def supersede(target: MacAddress): UIO[Unit] =
    withDelivery(target) { _ =>
      cancelled(invocation => invocation.target == target && invocation.hasUpdate).as(None)
    }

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
   * Accepts a device's acknowledgment of an update. The optimistic guard is dropped, so the device's own reports are
   * believed again. A registered device pushes its new state right away, so the state is only read if no push
   * arrives within the guard headroom. A newer update cancels that read. If the device turned itself off, the
   * updates before that are held for the next update. Nothing happens if a newer update is already on its way, since
   * that update will be acknowledged in turn.
   *
   * @param target         The MAC address of the device.
   * @param id             The correlation ID of the acknowledged request.
   * @param acknowledgedAt The time the acknowledgment was received.
   */
  def confirm(target: MacAddress, id: Int, acknowledgedAt: Long): UIO[Unit] =
    withDelivery(target) {
      case current @ Some(delivery) if !delivery.stage.sends(id) => ZIO.succeed(current)
      case current =>
        for
          _ <- store.clearAuthoritative(target)
          _ <- cancelled(invocation => invocation.target == target && invocation.method == GetPilotMethod)
          _ <- start(
            target :: Nil,
            GetPilotRequest(),
            Nil,
            acknowledgedAt,
            guardHeadroom,
            store.pushedSince(target, acknowledgedAt)
          )
        yield current.filter(_.holds).map(_.copy(stage = Delivery.Stage.Held))
    }

  /**
   * Accepts a device's rejection of an update. The rejected updates are dropped and the device's actual state is
   * read. Nothing happens if a newer update is already on its way.
   *
   * @param target The MAC address of the device.
   * @param id     The correlation ID of the rejected request.
   */
  def reject(target: MacAddress, id: Int): UIO[Unit] =
    withDelivery(target) {
      case current @ Some(delivery) if !delivery.stage.sends(id) => ZIO.succeed(current)
      case _ => reconcile(target).as(None)
    }

  /**
   * Reads a device's actual state after an update failure that cannot be traced to a request, unless an update is
   * on its way, which would be read after it is acknowledged.
   *
   * @param target The MAC address of the device.
   */
  def recheck(target: MacAddress): UIO[Unit] =
    withDelivery(target) {
      case current @ Some(delivery) if delivery.stage.isInstanceOf[Delivery.Stage.Sending] => ZIO.succeed(current)
      case current => reconcile(target).as(current)
    }

  /**
   * Cancels the in-flight invocations for the specified devices. Cancelled updates are parked, so [[redeliver]] can
   * send them again.
   *
   * @param targets The MAC addresses of the devices.
   * @param filter  Selects which of the devices' invocations to cancel.
   */
  def cancel(targets: Set[MacAddress], filter: Invocation => Boolean = _ => true): UIO[Unit] =
    ZIO.foreachDiscard(targets) { target =>
      withDelivery(target) { current =>
        cancelled(invocation => invocation.target == target && filter(invocation)).map(Dispatcher.parked(current, _))
      }
    }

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
            case true => invocations.remove(id).as(Completion.Answered(id, invocation.updates, invocation.issuedAt))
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
   * Cancels invocations that have been in flight for too long and drops updates that are too old to deliver.
   *
   * @param now The current time.
   */
  def expireStale(now: Long): UIO[Unit] =
    val cutoff = now - invocationTimeout.toMillis
    for
      _ <- cancelled(invocation => !invocation.hasUpdate && invocation.issuedAt < cutoff)
      devices <- deliveries.toList
      _ <- ZIO.foreachDiscard(devices) { (target, delivery) =>
        delivery.updateZIO { current =>
          cancelled(invocation => invocation.target == target && invocation.hasUpdate && invocation.issuedAt < cutoff)
            .map(Dispatcher.parked(current, _).filterNot(expired(_, now)))
        }
      }
    yield ()

  /**
   * Forgets the update history of a device that is no longer known.
   *
   * @param target The MAC address of the device.
   */
  def forget(target: MacAddress): UIO[Unit] =
    lastSent.remove(target) *> deliveries.get(target).flatMap(ZIO.foreachDiscard(_)(_.set(None)))

  /**
   * Runs an effect while the device is locked, replacing its delivery with the one the effect returns.
   *
   * @param target The MAC address of the device.
   * @param f      Returns the device's new delivery, given its current one.
   */
  private def withDelivery(target: MacAddress)(f: Option[Delivery] => UIO[Option[Delivery]]): UIO[Unit] =
    deliveries.get(target).flatMap {
      case Some(delivery) => ZIO.succeed(delivery)
      case None =>
        Ref.Synchronized.make(Option.empty[Delivery]).flatMap { created =>
          deliveries.putIfAbsent(target, created).map(_.getOrElse(created))
        }
    }.flatMap(_.updateZIO(f))

  /**
   * Returns true if a delivery is too old to apply.
   *
   * @param delivery The delivery.
   * @param now      The current time.
   */
  private def expired(delivery: Delivery, now: Long): Boolean =
    delivery.updatedAt < now - invocationTimeout.toMillis

  /**
   * Applies updates to a device optimistically and starts the invocation that sends them as one request. Only call
   * this while the device is locked.
   *
   * @param target  The MAC address of the device.
   * @param updates The updates to send, in the order they were made.
   * @param assumed The updates to apply optimistically.
   * @param now     The current time.
   * @return The correlation ID of the new invocation.
   */
  private def deliver(target: MacAddress, updates: List[Update], assumed: List[Update], now: Long): UIO[Int] = for
    inetAddress <- store.inetAddressOf(target)
    _ <- ZIO.foreachDiscard(inetAddress) { inetAddress =>
      ZIO.foreachDiscard(assumed)(assume(target, inetAddress, _, now))
    }
    started <- start(target :: Nil, Dispatcher.combine(updates).effective, updates, now)
  yield started.head.id

  /**
   * Drops the optimistic guard of a device and reads its actual state. Only call this while the device is locked, so
   * a concurrent update cannot lose its guard.
   *
   * @param target The MAC address of the device.
   */
  private def reconcile(target: MacAddress): UIO[Unit] =
    store.clearAuthoritative(target) *> send(target :: Nil, GetPilotRequest())

  /**
   * Cancels the in-flight invocations selected by the filter. A filter that can select an update must only select
   * one device's invocations, and that device must be locked.
   *
   * @param filter Selects the invocations to cancel.
   * @return The cancelled invocations.
   */
  private def cancelled(filter: Invocation => Boolean): UIO[List[Invocation]] = for
    inFlight <- invocations.toList
    selected = inFlight.collect { case (_, invocation) if filter(invocation) => invocation }
    _ <- ZIO.foreachDiscard(selected)(invocation => invocation.cancel *> invocations.remove(invocation.id))
  yield selected

  /**
   * Returns the devices that have an active invocation selected by the filter.
   *
   * @param filter Selects the invocations to consider.
   */
  private def active(filter: Invocation => Boolean): UIO[Set[MacAddress]] = for
    inFlight <- invocations.toList
    running <- ZIO.filter(inFlight.map(_._2).filter(filter))(_.isActive)
  yield running.map(_.target).toSet

  /**
   * Creates an invocation per target and forks the fiber that sends it.
   *
   * @param targets The MAC addresses of the devices to send to.
   * @param request The request to send.
   * @param updates The updates the request carries, if any.
   * @param now     The current time.
   * @param delay   The time to wait before sending, on top of any burst pacing.
   * @param skip    Checked after the delay: true abandons the invocation without sending it.
   * @return The new invocations.
   */
  private def start(
    targets: Iterable[MacAddress],
    request: Request,
    updates: List[Update],
    now: Long,
    delay: Duration = Duration.Zero,
    skip: UIO[Boolean] = ZIO.succeed(false)
  ): UIO[List[Invocation]] =
    ZIO.foreach(targets.toList.zipWithIndex) { (target, index) =>
      val pacing = if updates.isEmpty then burstPacing.toMillis * index else 0L
      val wait = Duration.fromMillis(pacing).plus(delay)
      for
        invocation <- Invocation.make(target, now, request.method, updates)
        _ <- invocations.put(invocation.id, invocation)
        sending = ZIO.when(!wait.isZero)(ZIO.sleep(wait)) *> skip.flatMap {
          case true => invocations.remove(invocation.id).unit
          case false => coalesce(invocation) *> transmit(invocation, request.withId(Some(invocation.id)), retryWaits)
        }
        fiber <- sending.forkIn(scope)
        _ <- invocation.attach(fiber)
      yield invocation
    }

  /**
   * Holds an update back until the coalescing window since the device's previous update has passed. A newer update
   * that arrives in the meantime cancels this one and carries its changes, so rapid updates reach the device at a
   * limited rate. Only one update per device is in flight at a time, so this never races another update.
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
   * While the device's IP address is unknown, the first attempt broadcasts discovery instead, and later attempts are
   * sent as soon as discovery finds the device.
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
                network.publish(Outgoing.Send(Set(inetAddress), request))
              case None =>
                ZIO.when(waits.size == retryWaits.size) {
                  network.publish(Outgoing.Broadcast(GetPilotRequest())) *>
                    ZIO.logWarning(s"Unable to resolve IP address for ${invocation.target}; broadcasting discovery.")
                }
            } *> ZIO.sleep(wait) *> transmit(invocation, request, remaining)
    }


  /**
   * Gives up on an unanswered invocation. An unanswered update is parked for [[redeliver]], or dropped if it was
   * already redelivered, and reconciled with the device's actual state. An unanswered state read marks the device
   * unreachable.
   *
   * @param invocation The invocation that timed out.
   * @param request    The request that went unanswered.
   */
  private def timeOut(invocation: Invocation, request: Request): UIO[Unit] =
    val giveUp =
      invocations.remove(invocation.id) *> ZIO.logWarning(s"Request timed out for ${invocation.target}: $request.")
    if invocation.hasUpdate then
      withDelivery(invocation.target) { current =>
        invocation.settle.flatMap {
          case true =>
            (giveUp *> reconcile(invocation.target)).as {
              current match
                case Some(delivery) if delivery.stage.sends(invocation.id) =>
                  Option.unless(delivery.redelivered)(delivery.copy(stage = Delivery.Stage.Parked))
                case other => other
            }
          case false => ZIO.succeed(current)
        }
      }
    else
      invocation.settle *> giveUp *> store.disconnect(invocation.target).when(request.method == GetPilotMethod).unit

/**
 * Factory for dispatchers.
 */
private object Dispatcher:

  /**
   * Creates a dispatcher.
   *
   * @param coalesceWindow    The minimum time between updates sent to the same device.
   * @param burstPacing       The delay between consecutive requests when one request goes to many devices.
   * @param invocationTimeout The time after which an invocation or an undelivered update is abandoned.
   * @param guardHeadroom     The extra time optimistic state stays guarded after the last attempt is due an answer,
   *                          and the time an acknowledged update waits for a push before its state is read.
   * @param responseTimeout   The time to wait for an answer after the only attempt when there are no retry backoffs.
   * @param retryBackoffs     The time to wait before each retry. After the final retry, the last backoff is waited
   *                          again to give it time to be answered.
   * @param store             The known devices.
   * @param network           The network service.
   * @param clock             The clock service.
   * @return A new dispatcher whose invocations are interrupted when the scope closes.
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
  ): URIO[Scope, Dispatcher] = for
    scope <- ZIO.scope
    invocations <- ConcurrentMap.make[Int, Invocation]()
    deliveries <- ConcurrentMap.make[MacAddress, Ref.Synchronized[Option[Delivery]]]()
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
    scope,
    invocations,
    deliveries,
    lastSent
  )

  /**
   * The updates a device has not acknowledged yet, or has acknowledged turning itself off after.
   *
   * @param updates     The updates, in the order they were made, without any that a later one fully replaces.
   * @param updatedAt   The time the latest update was made.
   * @param stage       What is being done with the updates.
   * @param redelivered True if the updates have been redelivered, so they are dropped if they time out again.
   */
  case class Delivery(updates: List[Update], updatedAt: Long, stage: Delivery.Stage, redelivered: Boolean):

    /** Returns true if the device turns itself off after the other updates, which are worth holding on to. */
    def holds: Boolean =
      combine(updates).state.contains(false) && updates.exists(_ != Update.Enabled(false))

  /**
   * Definitions associated with deliveries.
   */
  object Delivery:

    /**
     * What is being done with a delivery's updates.
     */
    enum Stage:

      /**
       * Being sent.
       *
       * @param id The correlation ID of the invocation sending the updates.
       */
      case Sending(id: Int)

      /** Not in flight, waiting for the device to be heard from. */
      case Parked

      /** Acknowledged with the device off, waiting to be combined with the next update. */
      case Held

      /**
       * Returns true if the specified invocation is sending the updates.
       *
       * @param id The correlation ID of the invocation.
       */
      def sends(id: Int): Boolean = this == Sending(id)

  /**
   * Returns one request with the combined effect of updates.
   *
   * @param updates The updates, in the order they were made.
   * @return One request with the effect of all the updates.
   */
  def combine(updates: List[Update]): SetPilotRequest =
    updates.map(SetPilotRequest.from).reduceLeft(_.andThen(_))

  /**
   * Appends an update to the updates before it, dropping the ones it fully replaces. Turning a device off only
   * replaces earlier changes to whether it is on, so turning it back on restores the rest.
   *
   * @param updates The earlier updates, in the order they were made.
   * @param next    The update that follows them.
   * @return The updates with the same combined effect.
   */
  def compact(updates: List[Update], next: Update): List[Update] =
    val normalized = next match
      case Update.Status(Status.Disabled) => Update.Enabled(false)
      case other => other
    updates.filterNot(replaces(normalized, _)) :+ normalized

  /**
   * Returns true if an update fully replaces the effect of an earlier one.
   *
   * @param next    The later update.
   * @param earlier The earlier update.
   */
  private def replaces(next: Update, earlier: Update): Boolean = (next, earlier) match
    case (Update.Status(_), _) => true
    case (Update.Enabled(false), Update.Enabled(_)) => true
    case (Update.Enabled(false), _) => false
    case (Update.Speed(_), Update.Speed(_)) => true
    case (Update.Speed(_), _) => false
    case (_, Update.Enabled(_)) => true
    case (Update.Brightness(_), Update.Brightness(_)) => true
    case (
      Update.Temperature(_) | Update.Color(_) | Update.Scene(_) | Update.Dynamic(_, _),
      Update.Temperature(_) | Update.Color(_) | Update.Scene(_) | Update.Dynamic(_, _) | Update.Speed(_)
    ) => true
    case _ => false

  /**
   * Parks a delivery if one of the cancelled invocations was sending it.
   *
   * @param delivery  The delivery, if any.
   * @param cancelled The cancelled invocations.
   * @return The delivery, parked if its invocation was cancelled.
   */
  def parked(delivery: Option[Delivery], cancelled: List[Invocation]): Option[Delivery] =
    delivery.map { delivery =>
      if cancelled.exists(invocation => delivery.stage.sends(invocation.id)) then
        delivery.copy(stage = Delivery.Stage.Parked)
      else delivery
    }
