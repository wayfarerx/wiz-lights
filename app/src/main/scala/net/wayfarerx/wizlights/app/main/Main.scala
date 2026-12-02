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

import scalafx.application.Platform
import scalafx.collections.ObservableBuffer
import scalafx.scene.Scene
import scalafx.scene.control.ListView
import scalafx.scene.layout.{BorderPane, Pane}
import scalafx.stage.Stage

import zio.{RIO, Scope, Task, ZIO, ZIOAppDefault}

import model.Light

/**
 * The entry point for the desktop application.
 */
object Main extends ZIOAppDefault:

  /* Start the JavaFX platform, then run until the user interface closes. */
  override def run: Task[Unit] =
    ZIO.scoped(platform *> userInterface)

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

  /** Shows the main window on the JavaFX thread, completing when it is closed. */
  private def userInterface: Task[Unit] =
    ZIO.async: callback =>
      Platform.runLater:
        try
          val stage = mainWindow
          stage.onHidden = _ => callback(ZIO.unit)
          stage.show()
        catch case NonFatal(thrown) => callback(ZIO.fail(thrown))

  /** Builds the main window, which shows the lights on the left and an empty panel on the right. */
  private def mainWindow: Stage =
    val lights = ObservableBuffer.empty[Light]

    val lightList = new ListView[Light](lights):
      prefWidth = 250
      cellFactory = (cell, light) => cell.text = light.macAddress

    new Stage:
      title = "WiZ Lights"
      width = 1024
      height = 768
      scene = new Scene:
        root = new BorderPane:
          left = lightList
          center = new Pane
