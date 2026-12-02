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

import scalafx.application.JFXApp3
import scalafx.beans.property.IntegerProperty
import scalafx.geometry.Pos
import scalafx.scene.Scene
import scalafx.scene.control.{Button, Label}
import scalafx.scene.layout.VBox

/**
 * The entry point for the desktop application.
 */
object Main extends JFXApp3:

  override def start(): Unit =
    val clickCount = IntegerProperty(0)

    val messageLabel = new Label:
      text <== clickCount.asString("Clicked %d times")

    val button = new Button("Click Me"):
      onAction = _ => clickCount.value += 1

    stage = new JFXApp3.PrimaryStage:
      title = "Hello Stage"
      width = 300
      height = 150
      scene = new Scene:
        root = new VBox:
          alignment = Pos.Center
          spacing = 20
          children = Seq(messageLabel, button)
