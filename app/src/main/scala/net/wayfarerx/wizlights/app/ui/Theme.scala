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

import scala.jdk.CollectionConverters.*

import javafx.scene.control as jfxsc
import javafx.stage.Window

import scalafx.geometry.Pos
import scalafx.scene.Node
import scalafx.scene.control.Label
import scalafx.scene.layout.VBox
import scalafx.scene.paint.Color as Paint
import scalafx.scene.text.Font

import model.MacAddress

/**
 * The layout, styles and colors shared by the views.
 *
 * A themed view has the [[StyleClass]] style class and loads the [[Stylesheet]] before its own stylesheet, which
 * gives it the shared color tokens and field styles. The stylesheet has a light and a dark palette, and JavaFX applies
 * the one the window's [[Appearance]] calls for, so nothing else in code depends on which is in use.
 *
 * Sizes are relative to the platform's default font, so the layout grows with the text when the user asks for larger
 * text. Sizes in code are written in pixels at the [[DesignFontSize]] and passed through [[scaled]], and sizes in the
 * stylesheets are written in `em`. Hairlines, such as borders, strokes and shadows, stay in pixels.
 */
private[app] object Theme:

  /** The size of the default font that the layout's sizes are written for: JavaFX's default on macOS. */
  private val DesignFontSize = 13.0

  /** How much larger the platform's default font is than the [[DesignFontSize]]. */
  private val Scale = Font.default.size / DesignFontSize

  /**
   * Scales a size written for the [[DesignFontSize]] to the platform's default font, as `em` does in the stylesheets.
   *
   * @param pixels The size in pixels at the design font size.
   * @return The size in pixels at the platform's default font size.
   */
  def scaled(pixels: Double): Double =
    pixels * Scale

  /** The stylesheet that holds the shared color tokens and field styles. */
  val Stylesheet: String = getClass.getResource("Theme.css").toExternalForm

  /** The style class of a themed view, which the shared color tokens are defined on. */
  val StyleClass = "themed"

  /** The style class of a scrolling view of details, which gives it the background that cards sit on. */
  val DetailsStyleClass = "details-view"

  /** The space around the content of a view of details. */
  val Margin: Double = scaled(24)

  /** The space between sections, which matches the padding of a card. */
  val Gutter: Double = scaled(20)

  /** The space between closely related items, such as slider rows or scene buttons. */
  val Spacing: Double = scaled(16)

  /** The width of a column of field names. */
  val LabelWidth: Double = scaled(110)

  /** The cool white component of custom colors. */
  private val CoolWhite = (201, 226, 255)

  /** The warm white component of custom colors. */
  private val WarmWhite = (255, 147, 44)

  /**
   * Creates a label with a style class.
   *
   * @param styleName The style class of the label.
   * @param text      The initial text of the label.
   * @return The label.
   */
  def styled(styleName: String, text: String = ""): Label =
    new Label(text):
      styleClass += styleName

  /**
   * Creates the prompt a view of details shows when there is nothing to show, which is removed from the layout while
   * it is hidden.
   *
   * @param title The title of the prompt.
   * @param text  The text below the title.
   * @return The prompt.
   */
  def placeholder(title: String, text: String): VBox =
    new VBox:
      alignment = Pos.Center
      styleClass += "placeholder"
      managed <== visible
      children = Seq(styled("placeholder-title", title), styled("placeholder-text", text))

  /**
   * Themes a dialog, makes it belong to a window and gives it the window's [[Appearance]]. Every dialog must be dressed before it is shown, because JavaFX's
   * own dialog styles don't follow the operating system's color scheme.
   *
   * @param dialog The dialog to theme.
   * @param owner  The window the dialog belongs to, if any.
   */
  def dress(dialog: jfxsc.Dialog[?], owner: Option[Window]): Unit =
    val pane = dialog.getDialogPane
    pane.getStyleClass.add(StyleClass)
    pane.getStylesheets.add(Stylesheet)
    owner.foreach(window => dialog.initOwner(window))
    Appearance.prepare(pane.getScene, Appearance.schemeOf(owner))

  /**
   * Replaces the style classes of a node, but only if they differ from the ones it has.
   *
   * Changing a node's style classes makes JavaFX restyle it and everything inside it, even when the new classes are
   * the same as the old ones, so views call this rather than assigning classes on every update.
   *
   * @param node    The node to restyle.
   * @param classes The style classes the node should have.
   */
  def restyle(node: Node, classes: String*): Unit =
    val current = node.delegate.getStyleClass
    if !(current.asScala == classes) then current.setAll(classes*)

  /**
   * Formats a MAC address for display: upper case, with its bytes separated by colons.
   *
   * @param macAddress The MAC address to format.
   * @return The formatted MAC address.
   */
  def display(macAddress: MacAddress): String =
    macAddress.toUpperCase.grouped(2).mkString(":")

  /**
   * Approximates the color of the channels of a custom color, including its white components.
   *
   * @param red   The red channel.
   * @param green The green channel.
   * @param blue  The blue channel.
   * @param cool  The cool white channel.
   * @param warm  The warm white channel.
   * @return The approximate color of the light.
   */
  def blend(red: Int, green: Int, blue: Int, cool: Int, warm: Int): Paint =
    def channel(base: Int, coolPart: Int, warmPart: Int): Double =
      base + cool * coolPart / 255.0 + warm * warmPart / 255.0
    rgb(
      channel(red, CoolWhite._1, WarmWhite._1),
      channel(green, CoolWhite._2, WarmWhite._2),
      channel(blue, CoolWhite._3, WarmWhite._3)
    )

  /**
   * Formats a color as a CSS hex color.
   *
   * @param color The color to format.
   * @return The CSS hex color.
   */
  def css(color: Paint): String =
    f"#${(color.red * 255).round}%02x${(color.green * 255).round}%02x${(color.blue * 255).round}%02x"

  /**
   * Creates an opaque color from channels that may be out of range.
   *
   * @param red   The red channel.
   * @param green The green channel.
   * @param blue  The blue channel.
   * @return The color with each channel clamped to 0 - 255.
   */
  def rgb(red: Double, green: Double, blue: Double): Paint =
    def clamp(channel: Double): Int = channel.round.toInt.max(0).min(255)
    Paint.rgb(clamp(red), clamp(green), clamp(blue))
