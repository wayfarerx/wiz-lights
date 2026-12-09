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

import scalafx.geometry.Pos
import scalafx.scene.control.{Label, Slider}
import scalafx.scene.image.{ImageView, WritableImage}
import scalafx.scene.layout.{HBox, Priority, Region, StackPane, VBox}
import scalafx.scene.paint.Color as Paint
import scalafx.scene.shape.{Circle, Rectangle}

import model.Color

/**
 * An editor for a custom color.
 *
 * It shows a wheel of every hue and saturation at full value, and a slider for each of the red, green, blue, cool white
 * and warm white channels, above which a preview shows the mixed color and its hex code. Picking a point on the wheel
 * sets the red, green and blue sliders, and moving those sliders moves the marker on the wheel.
 *
 * Each color the user picks or mixes is passed to `onChange`, and `onSettle` is called when they let go of the wheel
 * or a slider. Colors shown with [[show]] or [[reset]] are not reported, and are ignored while the user is picking a
 * color, so the light's reported state can't pull the editor out from under them.
 *
 * @param onChange Called with each color the user chooses.
 * @param onSettle Called when the user lets go of the wheel or a slider.
 */
final class ColorEditor(onChange: Color => Unit = _ => (), onSettle: () => Unit = () => ()) extends HBox:

  import ColorEditor.*

  /** The slider of each channel, in the order of [[Channels]]. */
  private val sliders = Channels.map: channel =>
    new Slider(0, MaxChannel, 0):
      hgrow = Priority.Always
      styleClass ++= Seq("color-slider", s"color-slider-${channel.toLowerCase}")

  /** The value of each channel, in the order of [[Channels]]. */
  private val values = Channels.map: _ =>
    new Label:
      prefWidth = Theme.scaled(32)
      minWidth = Region.UsePrefSize
      alignment = Pos.CenterRight
      styleClass += "field-value"

  /** The marker that shows where the red, green and blue channels fall on the wheel. */
  private val marker = new Circle:
    radius = MarkerRadius
    mouseTransparent = true
    styleClass += "color-marker"

  /**
   * The wheel of hues and saturations, which sets the red, green and blue channels where it is pressed or dragged.
   *
   * It is surrounded by a margin as wide as the marker reaches, so the marker never spills into the space around the
   * editor and a press just outside the wheel's edge still picks the color at the edge.
   */
  private val wheel = new StackPane:
    minWidth = WheelSize
    maxWidth = WheelSize
    minHeight = WheelSize
    maxHeight = WheelSize
    children = Seq(new ImageView(Wheel), marker)
    onMousePressed = event =>
      picking = true
      pick(event.getX - MarkerReach, event.getY - MarkerReach)
    onMouseDragged = event => pick(event.getX - MarkerReach, event.getY - MarkerReach)
    onMouseReleased = _ =>
      picking = false
      onSettle()

  /**
   * The preview of the mixed color, including its white channels. It is a shape, so its fill can be set directly
   * rather than through an inline style that has to be parsed on every change.
   */
  private val preview = new Rectangle:
    width = Theme.scaled(36)
    height = Theme.scaled(36)
    arcWidth = Theme.scaled(16)
    arcHeight = Theme.scaled(16)
    styleClass += "color-preview"

  /** The hex code of the red, green and blue channels. */
  private val hex = new Label:
    styleClass += "field-value"

  /* The wheel's margin already makes up most of the gutter, so only the rest of it is added beside the sliders. */
  spacing = Theme.Gutter - MarkerReach
  alignment = Pos.CenterLeft
  children = Seq(
    wheel,
    new VBox:
      spacing = Theme.Spacing
      hgrow = Priority.Always
      children = new HBox:
        spacing = Theme.Spacing
        alignment = Pos.CenterLeft
        children = Seq(preview, hex)
      +: Channels.indices.map: index =>
        new HBox:
          spacing = Theme.Spacing
          alignment = Pos.CenterLeft
          children = Seq(
            new Label(Channels(index)):
              prefWidth = Theme.scaled(44)
              minWidth = Region.UsePrefSize
              styleClass += "field-label"
            ,
            sliders(index),
            values(index)
          )
  )
  /** Whether several sliders are being moved at once, during which they don't each refresh the editor. */
  private var moving = false

  /** Whether the editor is showing a color it was given, rather than one the user chose. */
  private var showing = false

  /** Whether the user is pressing on the wheel. */
  private var picking = false

  /** The color last reported to `onChange`, if any. */
  private var reported: Option[Color] = None

  sliders.foreach: slider =>
    slider.value.onChange: (_, _, _) =>
      if !moving then
        refresh()
        if !showing then report()
    slider.valueChanging.onChange((_, _, changing) => if !changing then onSettle())
  refresh()

  /**
   * Shows a color, unless the user is picking one.
   *
   * @param color The color to show.
   */
  def show(color: Color): Unit =
    adopt(Seq(color.red, color.green, color.blue, color.cool, color.warm))

  /** Shows plain white, unless the user is picking a color: full red, green and blue, and no cool or warm white. */
  def reset(): Unit =
    adopt(Seq(MaxChannel, MaxChannel, MaxChannel, 0, 0))

  /**
   * Moves the sliders to channels the editor was given, without reporting them, unless the user is picking a color.
   *
   * @param channels The values of the channels, in the order of [[Channels]].
   */
  private def adopt(channels: Seq[Double]): Unit =
    if !picking && !sliders.exists(_.valueChanging.value) then
      showing = true
      try set(channels)
      finally showing = false
      reported = None

  /** Passes the color the sliders show to `onChange`, if it is valid and differs from the last one reported. */
  private def report(): Unit =
    val Seq(red, green, blue, cool, warm) = sliders.map(_.value.value.round.toInt): @unchecked
    Color.from(red, green, blue, cool, warm).toOption.filterNot(reported.contains).foreach: color =>
      reported = Some(color)
      onChange(color)

  /**
   * Moves the sliders to channel values, starting with the first slider, then refreshes the editor once.
   *
   * @param channels The values of the channels, in the order of [[Channels]]. Missing channels are left alone.
   */
  private def set(channels: Seq[Double]): Unit =
    moving = true
    try channels.zip(sliders).foreach((channel, slider) => slider.value = channel)
    finally moving = false
    refresh()

  /**
   * Sets the red, green and blue channels to the color at a point on the wheel, which is clamped to the wheel's edge.
   *
   * @param x The horizontal position of the point within the wheel.
   * @param y The vertical position of the point within the wheel.
   */
  private def pick(x: Double, y: Double): Unit =
    val dx = x - Radius
    val dy = y - Radius
    val color = Paint.hsb(hueAt(dx, dy), math.hypot(dx, dy).min(Radius) / Radius, 1.0)
    set(Seq(color.red, color.green, color.blue).map(_ * MaxChannel))
    report()

  /** Updates the values, the preview, the hex code and the marker to match the sliders, filling the marker with the color. */
  private def refresh(): Unit =
    val channels = sliders.map(_.value.value.round.toInt)
    values.zip(channels).foreach((label, value) => label.text = value.toString)
    val Seq(red, green, blue, cool, warm) = channels: @unchecked
    preview.fill = Theme.blend(red, green, blue, cool, warm)
    hex.text = f"#$red%02X$green%02X$blue%02X"
    val color = Paint.rgb(red, green, blue)
    marker.fill = color
    val distance = color.saturation * Radius
    marker.translateX = distance * math.cos(math.toRadians(color.hue))
    marker.translateY = distance * math.sin(math.toRadians(color.hue))

/**
 * Definitions associated with color editors.
 */
object ColorEditor:

  /** The names of the channels, in the order of their sliders. */
  private val Channels = IndexedSeq("Red", "Green", "Blue", "Cool", "Warm")

  /** The largest value of a channel. */
  private val MaxChannel = 255

  /** The diameter of the wheel, in whole pixels so its image fits it exactly. */
  private val Diameter = Theme.scaled(200).round.toInt

  /** The radius of the wheel. */
  private val Radius = Diameter / 2.0

  /** The radius of the marker on the wheel. */
  private val MarkerRadius = Theme.scaled(9)

  /** How far the marker reaches beyond its center, including its ring and shadow, which are drawn in pixels. */
  private val MarkerReach = MarkerRadius + 6

  /** The width and height of the wheel, including the margin the marker reaches into. */
  private val WheelSize = Diameter + 2 * MarkerReach

  /** The image of the wheel: hue by angle and saturation by distance from the center, at full value. */
  private lazy val Wheel: WritableImage =
    val image = new WritableImage(Diameter, Diameter)
    val writer = image.pixelWriter
    for
      y <- 0 until Diameter
      x <- 0 until Diameter
    do
      val dx = x + 0.5 - Radius
      val dy = y + 0.5 - Radius
      val distance = math.hypot(dx, dy)
      val opacity = (Radius - distance + 0.5).max(0).min(1)
      if opacity > 0 then writer.setColor(x, y, Paint.hsb(hueAt(dx, dy), (distance / Radius).min(1), 1.0, opacity))
    image

  /**
   * Returns the hue at an offset from the center of the wheel.
   *
   * @param dx The horizontal offset.
   * @param dy The vertical offset.
   * @return The hue in degrees, from 0 to 360.
   */
  private def hueAt(dx: Double, dy: Double): Double =
    (math.toDegrees(math.atan2(dy, dx)) + 360) % 360
