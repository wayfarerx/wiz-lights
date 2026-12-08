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
package app
package main

import java.util
import java.util.ArrayList
import java.util.concurrent.LinkedBlockingQueue

import scala.jdk.CollectionConverters.*

import zio.{Scope, UIO, URIO, ZIO}

/**
 * Hands values from the JavaFX thread to an effect, which handles them one at a time in the order they were offered.
 *
 * [[offer]] only adds a value to a queue, so the JavaFX thread never runs an effect or waits on one. A fiber takes the
 * values from the queue and handles them, and any still queued when the scope closes are handled before it finishes.
 * Values offered after that are never handled.
 *
 * @tparam A The type of value.
 * @param queue The values waiting to be handled, oldest first.
 */
private[main] final class Inbox[A] private (queue: LinkedBlockingQueue[A]):

  /**
   * Queues a value to be handled, without waiting for it.
   *
   * @param value The value to handle.
   */
  def offer(value: A): Unit =
    queue.add(value)
    ()

/**
 * Factory for inboxes.
 */
private[main] object Inbox:

  /**
   * Creates an inbox and starts handling its values in a fiber that runs while the scope is open.
   *
   * Each value is taken and handled without being interrupted part way, so none is lost when the fiber stops. The
   * values still queued then are handled by a finalizer.
   *
   * @tparam A The type of value.
   * @param handle The effect that handles each value.
   * @return The inbox.
   */
  def make[A](handle: A => UIO[Any]): URIO[Scope, Inbox[A]] =
    val queue = LinkedBlockingQueue[A]()
    val drain: UIO[Unit] =
      ZIO.succeed:
        val drained = util.ArrayList[A]()
        queue.drainTo(drained)
        drained.asScala.toList
      .flatMap(ZIO.foreachDiscard(_)(handle))
    val run: UIO[Nothing] =
      ZIO.uninterruptibleMask(restore => restore(ZIO.attemptBlockingInterrupt(queue.take()).orDie).flatMap(handle))
        .forever
    for
      _ <- ZIO.addFinalizer(drain)
      _ <- run.forkScoped
    yield Inbox(queue)
