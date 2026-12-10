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

import scala.collection.immutable.ListMap
import scala.util.control.NonFatal

import scalafx.CoreIncludes.*
import scalafx.application.Platform
import scalafx.scene.Scene
import scalafx.scene.control.SelectionMode
import scalafx.scene.input.KeyCode
import scalafx.scene.layout.{BorderPane, StackPane}
import scalafx.stage.Stage
import zio.{Clock, Queue, RIO, Ref, Scope, Task, URIO, ZIO, ZIOAppArgs, ZIOAppDefault, ZLayer}
import zio.stream.UStream
import backend.Configuration
import backend.main.LightingLive
import backend.network.NetworkLive
import model.{Light, MacAddress, Update}
import service.Lighting
import ui.{LightView, LightingView, LightsView, Theme}

/**
 * The entry point for the desktop application.
 */
object Main extends ZIOAppDefault:

  /* Log to a file when running as a packaged application. */
  override val bootstrap: ZLayer[ZIOAppArgs, Any, Any] = Logging.layer()

  /* Start the lighting service and the JavaFX platform, then run until the user interface closes. */
  override def run: Task[Unit] =
    lighting.provide(
      ZLayer.fromZIO(Configuration.make()),
      ZLayer.succeed(Clock.ClockLive),
      NetworkLive.layer,
      LightingLive.layer
    )

  /**
   * JavaFX's logger, held so the filter set on it by [[startup]] isn't lost if the logging framework only holds it
   * weakly.
   */
  private val javaFxLogger = java.util.logging.Logger.getLogger("javafx")

  /** The start of the warning JavaFX logs when it is loaded from the classpath. */
  private val UnsupportedConfiguration = "Unsupported JavaFX configuration"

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

  /**
   * Starts the JavaFX platform, completing once it is ready to run user interface code.
   *
   * JavaFX warns that it doesn't support being loaded from the classpath, as the application is, so that warning is
   * filtered out of JavaFX's log. Its other messages are still logged.
   */
  private def startup: Task[Unit] =
    ZIO.succeed:
      javaFxLogger.setFilter(record => !String.valueOf(record.getMessage).startsWith(UnsupportedConfiguration))
      Platform.implicitExit = false
    *> ZIO.async: callback =>
      try Platform.startup(() => callback(ZIO.unit))
      catch case NonFatal(thrown) => callback(ZIO.fail(thrown))

  /**
   * Shows the main window, keeping its tree of lights in sync with the lighting service until the window is closed.
   *
   * The settings, which hold the names the user has given to items, are loaded before the tree is built and saved in
   * the background as they change. The tree is built on the JavaFX thread, because building it on any other thread can
   * deadlock with JavaFX's own class initialization. It is built before the subscription starts and only updated on
   * that thread, so no event is missed.
   *
   * Renames are recorded in the settings, and changes the user makes to lights are sent to the lighting service, each
   * through an [[Inbox]], so they are handled in the order they were made without the JavaFX thread waiting on them.
   * The renames inbox is created after the settings, so renames still queued at the end are recorded before the
   * settings write their final changes. The outcome of a change is not reported back: the lighting service logs any
   * failure, and the change shows up in the tree and the details once the service reports it.
   *
   * @param lighting The lighting service to show the lights of.
   */
  private def userInterface(lighting: Lighting): RIO[Scope, Unit] =
    for
      settings <- Settings.make()
      initial <- settings.get
      renames <- Inbox.make[(String, Option[String])]((key, name) => settings.rename(key, name))
      changes <- Inbox.make[(MacAddress, Update)]((macAddress, update) => lighting.update(macAddress, update))
      tree <- onJavaFx(LightingView(initial, (key, name) => renames.offer(key -> name)))
      events <- lighting.subscribe
      _ <- show(events.map(_._1), tree)
      _ <- window(tree, (macAddress, update) => changes.offer(macAddress -> update))
    yield ()

  /**
   * Starts applying lights to the tree on the JavaFX thread, in fibers that run while the scope is open.
   *
   * Lights wait in a map, by MAC address, until the JavaFX thread is free to apply them. One fiber adds each light to
   * the map, replacing any older version of it, and another applies the whole map in one JavaFX task and waits for it
   * to finish before applying the next. So a burst of lights costs the JavaFX thread one task and one update per light,
   * rather than one task per light, and none waits any longer than it takes to apply the batch before it. A batch
   * that fails is logged, and the lights after it are still applied.
   *
   * @param lights The lights to apply, oldest first.
   * @param tree   The tree to apply them to.
   */
  private def show(lights: UStream[Light], tree: LightingView): URIO[Scope, Unit] =
    for
      pending <- Ref.make(ListMap.empty[MacAddress, Light])
      ready <- Queue.sliding[Unit](1)
      _ <- lights
        .foreach(light => pending.update(_.updated(light.macAddress, light)) *> ready.offer(()))
        .forkScoped
      _ <- (ready.take *> pending.getAndSet(ListMap.empty))
        .flatMap(batch => onJavaFx(batch.values.foreach(tree.update)).when(batch.nonEmpty))
        .catchAllCause(ZIO.logErrorCause("Unable to show lights.", _))
        .forever
        .forkScoped
    yield ()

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
   * @param tree    The tree of lights to show.
   * @param changes Called on the JavaFX thread with each change the user makes to a light.
   */
  private def window(tree: LightingView, changes: (MacAddress, Update) => Unit): Task[Unit] =
    ZIO.async: callback =>
      Platform.runLater:
        try
          val stage = mainWindow(tree, changes)
          stage.onHidden = _ => callback(ZIO.unit)
          stage.show()
        catch case NonFatal(thrown) => callback(ZIO.fail(thrown))

  /**
   * Builds the main window, which shows the tree of lights on the left and the details of the selected light on the
   * right.
   *
   * Any number of items can be selected, and pressing escape clears the selection unless an item is being renamed.
   * When a room or group, or several items, are selected, their lights are shown together, so they can be controlled
   * at once. Otherwise, the details show the selected light and its name, or a placeholder if nothing is selected. The tree keeps its
   * selection as lights move within it.
   *
   * @param tree    The tree of lights to show.
   * @param changes Called on the JavaFX thread with each change the user makes to a light.
   */
  private def mainWindow(tree: LightingView, changes: (MacAddress, Update) => Unit): Stage =
    tree.prefWidth = Theme.scaled(250)
    tree.selectionModel().selectionMode = SelectionMode.Multiple
    tree.onKeyPressed = event =>
      if event.code == KeyCode.Escape && tree.delegate.getEditingItem == null then tree.selectionModel().clearSelection()

    val details = new LightView(changes)
    tree.selectedName.onChange((_, _, selected) => details.name.value = selected)
    tree.selectedLight.onChange((_, _, selected) => details.light.value = selected)

    val group = new LightsView(changes)
    tree.selectedGroupName.onChange((_, _, selected) => group.name.value = selected)
    tree.selectedLights.onChange((_, _, selected) => group.lights.value = selected)
    group.visible <== group.lights =!= Seq.empty[model.Light]
    details.visible <== !group.visible

    new Stage:
      title = "WiZ Lights"
      width = Theme.scaled(1024)
      height = Theme.scaled(768)
      scene = new Scene:
        root = new BorderPane:
          left = tree
          center = new StackPane:
            children = Seq(details, group)

