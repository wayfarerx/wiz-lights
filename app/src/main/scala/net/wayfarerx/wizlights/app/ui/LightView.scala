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
import scalafx.scene.input.KeyCode
import scalafx.scene.layout.{StackPane, VBox}
import scalafx.stage.{Modality, Stage}

import model.{Light, MacAddress, Update}

/**
 * A view that displays all the information about a light and lets the user control it.
 *
 * The light being shown is held in the [[light]] property and its name in the [[name]] property. Either can be set
 * directly or bound to another property, and the view is updated in place whenever they change. The light is shown on
 * a [[LightCard]], titled with its name, or with its MAC address if it has none. Double-clicking the card's swatch or
 * title opens the light's [[DeviceView]] in a dialog, which must be closed before the window behind it can be used
 * again. A placeholder is shown while there is no light.
 *
 * @param changes      The function the card calls with each change the user makes, through its debouncer.
 * @param initialName  The name of the light to show initially, if it has one.
 * @param initialLight The light to show initially, if any.
 */
class LightView(
  changes: (MacAddress, Update) => Unit,
  initialName: Option[String] = None,
  initialLight: Option[Light] = None
) extends ScrollPane:

  import LightView.*

  /** The light this view shows, or none to show a placeholder. */
  val light: ObjectProperty[Option[Light]] = ObjectProperty(this, "light", initialLight)

  /** The name the user gave the light this view shows, or none if it has no name. */
  val name: ObjectProperty[Option[String]] = ObjectProperty(this, "name", initialName)

  /** The card that shows and controls the light. */
  private val card = LightCard(changes, Some(() => showDevice()), DeviceHint)

  /** The prompt shown when there is no light. */
  private val placeholder = Theme.placeholder("No light selected", "Choose a light from the list to see its details.")

  /** The card, with room around it, shown when there is a light. */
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
  light.onChange: (_, previous, current) =>
    if previous != current then show(current, previous.map(_.macAddress) != current.map(_.macAddress))
  name.onChange((_, previous, current) => if previous != current then show(light.value, switched = false))
  show(initialLight, switched = true)

  /**
   * Updates this view to show a light.
   *
   * @param current  The light to show, if any.
   * @param switched Whether this view has switched to a different light, rather than updated the same one.
   */
  private def show(current: Option[Light], switched: Boolean): Unit =
    placeholder.visible = current.isEmpty
    details.visible = current.isDefined
    current.foreach(shown => card.show(title(shown), Seq(shown), switched))

  /**
   * Returns the title of a light: its name, or its MAC address if it has none.
   *
   * @param shown The light.
   * @return The title of the light.
   */
  private def title(shown: Light): String =
    name.value.getOrElse(Theme.display(shown.macAddress))

  /**
   * Shows the device fields of the light being shown in a dialog, if there is a light.
   *
   * The dialog is owned by the window this view is in, which it blocks until it is closed, and it follows the light
   * while it is open. Pressing escape closes it.
   */
  private[ui] def showDevice(): Unit =
    light.value.foreach: shown =>
      val view = DeviceView(Some(shown))
      view.light <== light
      val dialog = new Stage
      dialog.title = s"${title(shown)} — Device"
      dialog.resizable = false
      dialog.scene = new scalafx.scene.Scene(view)
      dialog.scene.value.setOnKeyPressed(event => if event.getCode == KeyCode.Escape.delegate then dialog.hide())
      val window = Option(scene.value).flatMap(owner => Option(owner.getWindow))
      Appearance.prepare(dialog.scene.value, Appearance.schemeOf(window))
      window match
        case Some(owner) =>
          dialog.initOwner(owner)
          dialog.initModality(Modality.WindowModal)
        case None =>
          dialog.initModality(Modality.ApplicationModal)
      dialog.onHidden = _ => view.light.unbind()
      dialog.show()

/**
 * Definitions associated with light views.
 */
object LightView:

  /** The tooltip of the parts of the card that open the device dialog. */
  private val DeviceHint = "Double-click to see device details"
