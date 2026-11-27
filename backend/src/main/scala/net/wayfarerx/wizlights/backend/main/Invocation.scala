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

import java.util.concurrent.atomic.AtomicInteger

import zio.{Fiber, Ref, UIO, ZIO}

import model.*

import Invocation.Phase

/**
 * A single request to a single device that is waiting for its response.
 *
 * @param id       The correlation ID sent with the request.
 * @param target   The MAC address of the device the request was sent to.
 * @param issuedAt The time the request was issued.
 * @param method   The method of the request.
 * @param updates  The updates the request carries, in the order they were made, if any.
 * @param phase    The reference to the lifecycle phase of this invocation.
 */
private final class Invocation private(
  val id: Int,
  val target: MacAddress,
  val issuedAt: Long,
  val method: String,
  val updates: List[Update],
  phase: Ref[Phase]
):

  /** Returns true if this invocation carries an update. */
  def hasUpdate: Boolean = updates.nonEmpty

  /** Returns true if this invocation has not yet been completed or cancelled. */
  def isActive: UIO[Boolean] = phase.get.map(_ != Phase.Finished)

  /**
   * Attaches the fiber that sends this invocation, interrupting it right away if this invocation already finished.
   *
   * @param fiber The fiber that sends and retries this invocation.
   */
  def attach(fiber: Fiber[Nothing, Unit]): UIO[Unit] =
    phase.modify {
      case Phase.Finished => fiber.interrupt.unit -> Phase.Finished
      case _ => ZIO.unit -> Phase.Running(fiber)
    }.flatten

  /** Cancels this invocation and interrupts its fiber. */
  def cancel: UIO[Unit] = finish.unit

  /**
   * Completes this invocation if the specified device is its target.
   *
   * @param macAddress The MAC address of the device that responded.
   * @return True if this call completed the invocation.
   */
  def complete(macAddress: MacAddress): UIO[Boolean] =
    if macAddress == target then finish else ZIO.succeed(false)

  /**
   * Marks this invocation finished without interrupting its fiber, so its own fiber can give up on it.
   *
   * @return True if this call finished the invocation.
   */
  def settle: UIO[Boolean] =
    phase.modify {
      case Phase.Finished => false -> Phase.Finished
      case _ => true -> Phase.Finished
    }

  /** Marks this invocation finished and interrupts its fiber, returning true if it was still active. */
  private def finish: UIO[Boolean] =
    phase.getAndSet(Phase.Finished).flatMap {
      case Phase.Running(fiber) => fiber.interrupt.as(true)
      case Phase.Pending => ZIO.succeed(true)
      case Phase.Finished => ZIO.succeed(false)
    }

/**
 * Factory for invocations.
 */
private object Invocation:

  /** Generator for invocation IDs. */
  private val ids = AtomicInteger(0)

  /**
   * Creates a new invocation.
   *
   * @param target The MAC address of the device that is being invoked.
   * @param now    The current time.
   * @param method The method of the request.
   * @param updates The updates the request carries, in the order they were made, if any.
   * @return A new invocation.
   */
  def make(target: MacAddress, now: Long, method: String, updates: List[Update]): UIO[Invocation] =
    for
      id <- nextId
      phase <- Ref.make[Phase](Phase.Pending)
    yield Invocation(id, target, now, method, updates, phase)

  /** Generates the next available invocation ID, which is always positive. */
  private def nextId: UIO[Int] =
    ZIO.succeed(ids.incrementAndGet & Int.MaxValue).flatMap {
      case 0 => nextId
      case nonZero => ZIO.succeed(nonZero)
    }

  /**
   * The lifecycle phases of an invocation.
   */
  enum Phase:

    /** Created, but its fiber has not been attached yet. */
    case Pending

    /**
     * Being sent and retried.
     *
     * @param fiber The fiber that sends and retries the invocation.
     */
    case Running(fiber: Fiber[Nothing, Unit])

    /** Completed or cancelled. */
    case Finished
