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
import scala.util.control.NonFatal

import scalafx.Includes.*
import scalafx.application.Platform
import scalafx.scene.Scene
import scalafx.scene.control.SelectionMode
import scalafx.scene.input.KeyCode
import scalafx.scene.layout.BorderPane
import scalafx.stage.Stage
import zio.{Clock, RIO, Scope, Task, UIO, URIO, ZIO, ZIOAppDefault, ZLayer}
import backend.Configuration
import backend.main.LightingLive
import backend.network.NetworkLive
import model.{MacAddress, Update}
import service.Lighting
import ui.{LightView, LightingView}

/**
 * The entry point for the desktop application.
 */
object Main extends ZIOAppDefault:

  /** The changes the user has made to lights that are waiting to be sent to the lighting service, oldest first. */
  private val changes = LinkedBlockingQueue[(MacAddress, Update)]()

  /* Start the lighting service and the JavaFX platform, then run until the user interface closes. */
  override def run: Task[Unit] =
    lighting.provide(
      ZLayer.fromZIO(Configuration.make()),
      ZLayer.succeed(Clock.ClockLive),
      NetworkLive.layer,
      LightingLive.layer
    )

  /** Runs the user interface while the lighting service is available, so it starts before and closes after it. */
  private def lighting: RIO[Lighting, Unit] =
    ZIO.serviceWithZIO[Lighting](lighting => ZIO.scoped(platform *> userInterface(lighting)))

  /**
   * Starts the JavaFX platform and exits it when the scope closes.
   *
   * The exit is queued on the JavaFX thread rather than awaited, because `Platform.exit` blocks on that thread, which
   * stops servicing requests during JVM shutdown on macOS.
   */
  private def platform: RIO[Scope, Unit] =
    ZIO.acquireRelease(startup)(_ => ZIO.succeed(Platform.runLater(Platform.exit())))

  /** Starts the JavaFX platform, completing once it is ready to run user interface code. */
  private def startup: Task[Unit] =
    ZIO.succeed(Platform.implicitExit = false) *> ZIO.async: callback =>
      try Platform.startup(() => callback(ZIO.unit))
      catch case NonFatal(thrown) => callback(ZIO.fail(thrown))

  /**
   * Shows the main window, keeping its tree of lights in sync with the lighting service until the window is closed.
   *
   * The settings, which hold the names the user has given to items, are loaded before the tree is built and saved in
   * the background as they change. The tree is built on the JavaFX thread before the subscription starts, and only
   * updated on that thread, so no event is missed. Changes the user makes to lights are sent to the lighting service
   * by a background fiber, in the order they were made. Building it on any other thread can deadlock with JavaFX's own class initialization.
   *
   * @param lighting The lighting service to show the lights of.
   */
  private def userInterface(lighting: Lighting): RIO[Scope, Unit] =
    for
      settings <- Settings.make()
      initial <- settings.get
      rename <- renamer(settings)
      tree <- onJavaFx(LightingView(initial, rename))
      events <- lighting.subscribe
      _ <- events.foreach((light, _) => ZIO.succeed(Platform.runLater(tree.update(light)))).forkScoped
      _ <- updater(lighting).forkScoped
      _ <- window(tree)
    yield ()

  /**
   * Starts recording renames in the settings, returning the function the tree calls with each one.
   *
   * The function only adds the rename to a queue, so the JavaFX thread never runs an effect or waits on one. A fiber
   * records the queued renames in order, and any still queued when the scope closes are recorded before the settings
   * write their final changes.
   *
   * @param settings The settings to record renames in.
   * @return A function that queues an item's new name, or the removal of its name, by key.
   */
  private def renamer(settings: Settings): URIO[Scope, (String, Option[String]) => Unit] =
    val queue = LinkedBlockingQueue[(String, Option[String])]()
    val drain: UIO[Unit] =
      ZIO.succeed:
        val drained = util.ArrayList[(String, Option[String])]()
        queue.drainTo(drained)
        drained.asScala.toList
      .flatMap(ZIO.foreachDiscard(_)((key, name) => settings.rename(key, name)))
    val record: UIO[Nothing] =
      ZIO.uninterruptibleMask(restore => restore(ZIO.attemptBlockingInterrupt(queue.take()).orDie)
        .flatMap((key, name) => settings.rename(key, name))).forever
    for
      _ <- ZIO.addFinalizer(drain)
      _ <- record.forkScoped
    yield (key, name) =>
      queue.add(key -> name)
      ()

  /**
   * Sends each change queued by [[onChanges]] to the lighting service, waiting for the next one when none are queued.
   *
   * @param lighting The lighting service to send changes to.
   * @return An effect that sends changes until it is interrupted.
   */
  private def updater(lighting: Lighting): UIO[Nothing] =
    ZIO.attemptBlockingInterrupt(changes.take()).orDie
      .flatMap((macAddress, update) => lighting.update(macAddress, update))
      .forever

  /**
   * Evaluates an expression on the JavaFX thread.
   *
   * @tparam A The type of the result.
   * @param f The expression to evaluate.
   * @return The result of the expression.
   */
  private def onJavaFx[A](f: => A): Task[A] =
    ZIO.async: callback =>
      Platform.runLater:
        try
          val result = f
          callback(ZIO.succeed(result))
        catch case NonFatal(thrown) => callback(ZIO.fail(thrown))

  /**
   * Shows the main window on the JavaFX thread, completing when it is closed.
   *
   * @param tree The tree of lights to show.
   */
  private def window(tree: LightingView): Task[Unit] =
    ZIO.async: callback =>
      Platform.runLater:
        try
          val stage = mainWindow(tree)
          stage.onHidden = _ => callback(ZIO.unit)
          stage.show()
        catch case NonFatal(thrown) => callback(ZIO.fail(thrown))

  /**
   * Builds the main window, which shows the tree of lights on the left and the details of the selected light on the
   * right.
   *
   * At most one item can be selected, and pressing escape clears the selection unless an item is being renamed. The
   * details show the selected light and its name, or a placeholder if nothing, a room or a group is selected. The tree keeps its selection as lights move within it.
   *
   * @param tree The tree of lights to show.
   */
  private def mainWindow(tree: LightingView): Stage =
    tree.prefWidth = 250
    tree.selectionModel().selectionMode = SelectionMode.Single
    tree.onKeyPressed = event =>
      if event.code == KeyCode.Escape && tree.delegate.getEditingItem == null then tree.selectionModel().clearSelection()

    val details = new LightView(onChanges)
    tree.selectedName.onChange((_, _, selected) => details.name.value = selected)
    tree.selectedLight.onChange((_, _, selected) => details.light.value = selected)

    new Stage:
      title = "WiZ Lights"
      width = 1024
      height = 768
      scene = new Scene:
        root = new BorderPane:
          left = tree
          center = details

  /**
   * Queues a change the user made to a light, to be sent to the lighting service without waiting for it.
   *
   * This is called on the JavaFX thread, so it never runs an effect or waits on one. It only adds the change to a
   * queue, which a fiber started by [[userInterface]] drains into [[Lighting.update]]. The outcome is not reported
   * back: the lighting service logs any failure, and the change shows up in the tree and the details once the service
   * reports it. Changes queued after the user interface closes are never sent.
   *
   * @param macAddress The MAC address of the light to change.
   * @param update     The change to make.
   */
  private def onChanges(macAddress: MacAddress, update: Update): Unit =
    changes.add(macAddress -> update)
