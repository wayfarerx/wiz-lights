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

import scala.util.control.NonFatal

import scalafx.Includes.*
import scalafx.application.Platform
import scalafx.collections.ObservableBuffer
import scalafx.scene.Scene
import scalafx.scene.control.{ListView, SelectionMode}
import scalafx.scene.input.KeyCode
import scalafx.scene.layout.BorderPane
import scalafx.stage.Stage

import zio.{Clock, RIO, Scope, Task, ZIO, ZIOAppDefault, ZLayer}

import backend.Configuration
import backend.main.LightingLive
import backend.network.NetworkLive
import model.{Light, MacAddress}
import service.Lighting
import ui.LightView

/**
 * The entry point for the desktop application.
 */
object Main extends ZIOAppDefault:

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
   * Shows the main window, keeping its list of lights in sync with the lighting service until the window is closed.
   *
   * @param lighting The lighting service to show the lights of.
   */
  private def userInterface(lighting: Lighting): RIO[Scope, Unit] =
    val lights = ObservableBuffer.empty[Light]
    for
      events <- lighting.subscribe
      _ <- events.foreach((light, _) => ZIO.succeed(Platform.runLater(show(lights, light)))).forkScoped
      _ <- window(lights)
    yield ()

  /**
   * Applies a light event to the list of lights on the JavaFX thread. A light with neither status nor info has been
   * forgotten by the lighting service and is removed; any other light is inserted or replaced in MAC address order.
   *
   * @param lights The list of lights to update.
   * @param light  The light from the event.
   */
  private def show(lights: ObservableBuffer[Light], light: Light): Unit =
    val index = lights.indexWhere(_.macAddress == light.macAddress)
    if light.status.isEmpty && light.info.isEmpty then
      if index >= 0 then lights.remove(index)
    else if index >= 0 then lights(index) = light
    else
      val after = lights.indexWhere(Ordering[Light].gt(_, light))
      lights.insert(if after >= 0 then after else lights.size, light)

  /**
   * Shows the main window on the JavaFX thread, completing when it is closed.
   *
   * @param lights The list of lights to show.
   */
  private def window(lights: ObservableBuffer[Light]): Task[Unit] =
    ZIO.async: callback =>
      Platform.runLater:
        try
          val stage = mainWindow(lights)
          stage.onHidden = _ => callback(ZIO.unit)
          stage.show()
        catch case NonFatal(thrown) => callback(ZIO.fail(thrown))

  /**
   * Builds the main window, which shows the lights on the left and the details of the selected light on the right.
   *
   * At most one light can be selected, and pressing escape clears the selection. Lights are replaced in the list as they change, which can disturb the
   * selection, so the selected light is remembered by MAC address before each change and selected again after it.
   *
   * @param lights The list of lights to show.
   */
  private def mainWindow(lights: ObservableBuffer[Light]): Stage =
    var remembered = Option.empty[MacAddress]
    lights.onChange((_, _) => remembered = Option(lightList.selectionModel().getSelectedItem).map(_.macAddress))

    lazy val lightList: ListView[Light] = new ListView[Light](lights):
      prefWidth = 250
      cellFactory = (cell, light) => cell.text = light.macAddress
      selectionModel().selectionMode = SelectionMode.Single
      onKeyPressed = event => if event.code == KeyCode.Escape then selectionModel().clearSelection()

    val details = new LightView
    lightList.selectionModel().selectedItem.onChange((_, _, selected) => details.light.value = Option(selected))
    lights.onChange: (_, _) =>
      val selection = lightList.selectionModel()
      remembered.map(macAddress => lights.indexWhere(_.macAddress == macAddress)).filter(_ >= 0).foreach: index =>
        if selection.getSelectedIndex != index then selection.clearAndSelect(index)
      details.light.value = Option(selection.getSelectedItem)

    new Stage:
      title = "WiZ Lights"
      width = 1024
      height = 768
      scene = new Scene:
        root = new BorderPane:
          left = lightList
          center = details
