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

import zio.{Scope, ZIO}
import zio.test.*

import model.*
import protocol.*

import RecordingNetwork.*

/**
 * Specifications for invocations.
 */
object InvocationSpec extends ZIOSpecDefault:

  /** The target of the invocations. */
  val target: MacAddress = mac("aabbccddeeff")

  override def spec: Spec[TestEnvironment & Scope, Any] = suite("InvocationSpec")(
    test("make records the request and starts active") {
      for
        plain <- Invocation.make(target, 7L, GetPilotMethod, Nil)
        update <- Invocation.make(target, 8L, SetPilotMethod, Update.Enabled(true) :: Nil)
        active <- plain.isActive
      yield assertTrue(
        plain.id > 0,
        update.id != plain.id,
        plain.target == target,
        plain.issuedAt == 7L,
        plain.method == GetPilotMethod,
        !plain.hasUpdate,
        update.hasUpdate,
        update.updates == Update.Enabled(true) :: Nil,
        active
      )
    },
    test("cancel interrupts the attached fiber and finishes the invocation") {
      for
        invocation <- Invocation.make(target, 0L, GetPilotMethod, Nil)
        fiber <- ZIO.never.unit.fork
        _ <- invocation.attach(fiber)
        _ <- invocation.cancel
        exit <- fiber.await
        active <- invocation.isActive
      yield assertTrue(exit.isInterrupted, !active)
    },
    test("cancel finishes an invocation that has no fiber yet") {
      for
        invocation <- Invocation.make(target, 0L, GetPilotMethod, Nil)
        _ <- invocation.cancel
        active <- invocation.isActive
        again <- invocation.complete(target)
      yield assertTrue(!active, !again)
    },
    test("attach interrupts the fiber right away if the invocation already finished") {
      for
        invocation <- Invocation.make(target, 0L, GetPilotMethod, Nil)
        _ <- invocation.cancel
        fiber <- ZIO.never.unit.fork
        _ <- invocation.attach(fiber)
        exit <- fiber.await
      yield assertTrue(exit.isInterrupted)
    },
    test("complete only finishes the invocation for its target") {
      for
        invocation <- Invocation.make(target, 0L, GetPilotMethod, Nil)
        other <- invocation.complete(mac("112233445566"))
        stillActive <- invocation.isActive
        first <- invocation.complete(target)
        second <- invocation.complete(target)
      yield assertTrue(!other, stillActive, first, !second)
    },
    test("settle finishes the invocation without interrupting its fiber") {
      for
        invocation <- Invocation.make(target, 0L, GetPilotMethod, Nil)
        fiber <- ZIO.never.unit.fork
        _ <- invocation.attach(fiber)
        first <- invocation.settle
        second <- invocation.settle
        status <- fiber.status
        _ <- fiber.interrupt
      yield assertTrue(first, !second, !status.isDone)
    },
    test("ids skip zero when the generator wraps around") {
      // The generator is private, so it is reached by reflection and restored past its previous value afterwards.
      val field = Invocation.getClass.getDeclaredFields.find(_.getType == classOf[AtomicInteger]).get
      field.setAccessible(true)
      val ids = field.get(Invocation).asInstanceOf[AtomicInteger]
      ZIO.acquireReleaseWith(ZIO.succeed(ids.getAndSet(-1)))(previous => ZIO.succeed(ids.set(previous + 1000))) { _ =>
        Invocation.make(target, 0L, GetPilotMethod, Nil).map(invocation => assertTrue(invocation.id > 0))
      }
    }
  )
