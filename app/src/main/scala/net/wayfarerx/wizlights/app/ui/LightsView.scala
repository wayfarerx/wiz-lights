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
package ui

import scalafx.beans.property.ObjectProperty
import scalafx.geometry.{Insets, Pos}
import scalafx.scene.control.ScrollPane
import scalafx.scene.layout.{StackPane, VBox}

import model.{Light, MacAddress, Update}

/**
 * A view that shows the lights of a room or group together and lets the user control them all at once.
 *
 * The lights being shown are held in the [[lights]] property and the label of their room or group in the [[name]]
 * property. Either can be set directly or bound to another property, and the view is updated in place whenever they
 * change. The lights are shown on a [[LightCard]] titled with the label, which shows what they agree on and sends
 * every change the user makes to each of them. A placeholder is shown while there are no lights.
 *
 * @param changes       The function the card calls with each change the user makes to a light, through its debouncer.
 * @param initialName   The label of the room or group to show initially, if any.
 * @param initialLights The lights to show initially.
 */
class LightsView(
  changes: (MacAddress, Update) => Unit,
  initialName: Option[String] = None,
  initialLights: Seq[Light] = Seq.empty
) extends ScrollPane:

  /** The lights this view shows, or none to show a placeholder. */
  val lights: ObjectProperty[Seq[Light]] = ObjectProperty(this, "lights", initialLights)

  /** The label of the room or group whose lights this view shows, if any. */
  val name: ObjectProperty[Option[String]] = ObjectProperty(this, "name", initialName)

  /** The card that shows and controls the lights. */
  private val card = LightCard(changes)

  /** The prompt shown when there are no lights. */
  private val placeholder = Theme.placeholder("No room or group selected", "Choose a room or group from the list.")

  /** The card, with room around it, shown when there are lights. */
  private val details = new VBox:
    padding = Insets(Theme.Margin)
    managed <== visible
    children = Seq(card)

  fitToWidth = true
  styleClass ++= Seq(Theme.StyleClass, Theme.DetailsStyleClass)
  stylesheets += Theme.Stylesheet
  content = new StackPane:
    alignment = Pos.TopCenter
    children = Seq(placeholder, details)
  lights.onChange: (_, previous, current) =>
    if previous != current then show(current, previous.map(_.macAddress).toSet != current.map(_.macAddress).toSet)
  name.onChange((_, previous, current) => if previous != current then show(lights.value, switched = false))
  show(initialLights, switched = true)

  /**
   * Updates this view to show lights.
   *
   * @param current  The lights to show.
   * @param switched Whether this view has switched to different lights, rather than updated the same ones.
   */
  private def show(current: Seq[Light], switched: Boolean): Unit =
    placeholder.visible = current.isEmpty
    details.visible = current.nonEmpty
    if current.nonEmpty then card.show(name.value.getOrElse("Lights"), current, switched)
