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
import scalafx.scene.control.Label
import scalafx.scene.layout.{ColumnConstraints, GridPane, Priority}

import model.Light

/**
 * A view that displays the device fields of a light: its IP address, MAC address, module, firmware and device type.
 *
 * The view is self-contained, with its own stylesheet and padding, so it can be shown on its own, such as in a window
 * of its own. Its nodes are built once. The light being shown is held in the [[light]] property, which can be set
 * directly or bound to another property, and the fields are updated in place whenever it changes. Each field shows its
 * value, or that it is unknown. Every field is unknown while there is no light.
 *
 * @param initialLight The light to show initially, if any.
 */
final class DeviceView(initialLight: Option[Light] = None) extends GridPane:

  import DeviceView.*

  /** The light this view shows, or none to show every field as unknown. */
  val light: ObjectProperty[Option[Light]] = ObjectProperty(this, "light", initialLight)

  /** The fields, each of which shows a value or that it is unknown, in the order they are listed. */
  private val ipAddress, macAddress, module, firmware, deviceType = new Label

  hgap = Theme.Gutter
  vgap = Theme.Spacing
  padding = Insets(Theme.Gutter)
  alignment = Pos.TopLeft
  styleClass ++= Seq(Theme.StyleClass, "device-view")
  stylesheets ++= Seq(Theme.Stylesheet, Stylesheet)
  columnConstraints = Seq(
    new ColumnConstraints:
      minWidth = Theme.LabelWidth
      prefWidth = Theme.LabelWidth
    ,
    new ColumnConstraints:
      hgrow = Priority.Always
  )
  Seq(
    "IP address" -> ipAddress,
    "MAC address" -> macAddress,
    "Module" -> module,
    "Firmware" -> firmware,
    "Device type" -> deviceType
  ).zipWithIndex.foreach:
    case ((name, field), index) =>
      add(Theme.styled("field-label", name), 0, index)
      add(field, 1, index)
  light.onChange((_, previous, current) => if previous != current then show(current))
  show(initialLight)

  /**
   * Updates the fields to show a light.
   *
   * @param current The light to show, if any.
   */
  private def show(current: Option[Light]): Unit =
    showField(ipAddress, current.flatMap(_.ipAddress))
    showField(macAddress, current.map(shown => Theme.display(shown.macAddress)))
    showField(module, current.flatMap(_.module))
    showField(firmware, current.flatMap(_.firmware))
    showField(deviceType, current.flatMap(_.device))

  /**
   * Updates a field to show a value, or that the value is unknown.
   *
   * @param field The label of the field.
   * @param value The value of the field, if known.
   */
  private def showField(field: Label, value: Option[Any]): Unit =
    field.text = value.fold("Unknown")(_.toString)
    Theme.restyle(field, if value.isDefined then "field-value" else "field-missing")

/**
 * Definitions associated with device views.
 */
object DeviceView:

  /** The stylesheet that styles device views. */
  private val Stylesheet = getClass.getResource("DeviceView.css").toExternalForm
