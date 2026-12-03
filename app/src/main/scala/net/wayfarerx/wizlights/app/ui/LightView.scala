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

import scalafx.Includes.*
import scalafx.beans.property.ObjectProperty
import scalafx.geometry.{Insets, Pos}
import scalafx.scene.Node
import scalafx.scene.control.{Label, ProgressBar, ScrollPane}
import scalafx.scene.effect.DropShadow
import scalafx.scene.layout.{ColumnConstraints, GridPane, HBox, Priority, Region, StackPane, VBox}
import scalafx.scene.paint.{Color as Paint, CycleMethod, LinearGradient, Stop}
import scalafx.scene.shape.Circle

import model.{Brightness, Color, Light, Scene, Signal, Speed, Status, Temperature}

/**
 * A view that displays all the information about a light.
 *
 * The light being shown is held in the [[light]] property, so it can be set directly or bound to another property.
 *
 * @param initial The light to show initially, if any.
 */
class LightView(initial: Option[Light] = None) extends ScrollPane:

  /** The light this view shows, or none to show a placeholder. */
  val light: ObjectProperty[Option[Light]] = ObjectProperty(this, "light", initial)

  fitToWidth = true
  styleClass += "light-view"
  stylesheets += LightView.Stylesheet
  light.onChange((_, _, current) => render(current))
  render(initial)

  /**
   * Replaces the contents of this view with the information about a light.
   *
   * @param current The light to show, if any.
   */
  private def render(current: Option[Light]): Unit =
    content = current.fold(LightView.placeholder)(LightView.details)

/**
 * Definitions associated with light views.
 */
object LightView:

  /** The stylesheet that styles light views. */
  private val Stylesheet = getClass.getResource("LightView.css").toExternalForm

  /** The color of a light that is reachable but switched off. */
  private val OffColor = Paint.rgb(58, 62, 70)

  /** The cool white component of custom colors. */
  private val CoolWhite = (201, 226, 255)

  /** The warm white component of custom colors. */
  private val WarmWhite = (255, 147, 44)

  /** Creates the contents shown when there is no light. */
  private def placeholder: Node =
    new VBox:
      alignment = Pos.Center
      styleClass += "placeholder"
      children = Seq(
        new Label("No light selected"):
          styleClass += "placeholder-title"
        ,
        new Label("Choose a light from the list to see its details."):
          styleClass += "placeholder-text"
      )

  /**
   * Creates the contents that describe a light.
   *
   * @param light The light to describe.
   * @return The contents that describe the light.
   */
  private def details(light: Light): Node =
    new VBox:
      spacing = 16
      padding = Insets(24)
      children = Seq(header(light), card("Status", status(light.status)), card("Device", device(light)))

  /**
   * Creates the header that identifies a light and summarizes its state.
   *
   * @param light The light to identify.
   * @return The header for the light.
   */
  private def header(light: Light): Node =
    val (badgeText, badgeStyle) = light.status match
      case None => "Unreachable" -> "badge-unreachable"
      case Some(Status.Disabled) => "Off" -> "badge-off"
      case Some(_: Status.Enabled) => "On" -> "badge-on"
    new HBox:
      spacing = 20
      alignment = Pos.CenterLeft
      styleClass += "card"
      children = Seq(
        swatch(light.status),
        new VBox:
          spacing = 4
          hgrow = Priority.Always
          children = Seq(
            new Label(formatMac(light.macAddress)):
              styleClass += "title"
            ,
            new Label(light.ipAddress.fold("No known address")(ip => ip)):
              styleClass += "subtitle"
          )
        ,
        new Label(badgeText):
          styleClass ++= Seq("badge", badgeStyle)
      )

  /**
   * Creates a swatch that shows roughly what a light looks like.
   *
   * @param status The status of the light, if known.
   * @return The swatch for the light.
   */
  private def swatch(status: Option[Status]): Node =
    val circle = new Circle:
      radius = 30
      styleClass += "swatch"
    status match
      case None =>
        circle.fill = Paint.Transparent
        circle.styleClass += "swatch-unknown"
      case Some(Status.Disabled) =>
        circle.fill = OffColor
      case Some(enabled: Status.Enabled) =>
        val paint = enabled match
          case Status.White(temperature, _) => kelvin(temperature)
          case Status.Custom(color, _) => blend(color)
          case Status.Defined.Static(_, _) => kelvin(Temperature.Medium)
          case Status.Defined.Dynamic(_, _, _) => Paint.web("#ff7eb3")
        circle.fill = enabled match
          case _: Status.Defined.Dynamic =>
            LinearGradient(0, 0, 1, 1, true, CycleMethod.NoCycle,
              Stop(0, Paint.web("#ff7eb3")), Stop(0.5, Paint.web("#7afcff")), Stop(1, Paint.web("#feff9c")))
          case _ => paint
        circle.effect = new DropShadow(28, paint):
          spread = 0.25
    new StackPane:
      minWidth = 72
      minHeight = 72
      children = Seq(circle)

  /**
   * Creates the rows that describe the status of a light.
   *
   * @param status The status of the light, if known.
   * @return The rows that describe the status.
   */
  private def status(status: Option[Status]): Node = status match
    case None =>
      note("This light is not responding, so its status is unknown.")
    case Some(Status.Disabled) =>
      note("This light is switched off.")
    case Some(enabled: Status.Enabled) =>
      val brightness = "Brightness" -> meter(fraction(enabled.brightness, Brightness.Dimmest, Brightness.Brightest), s"${enabled.brightness}%")
      val rows = enabled match
        case Status.White(temperature, _) => Seq(
          "Mode" -> value("White"),
          "Temperature" -> meter(fraction(temperature, Temperature.Warmest, Temperature.Coolest), s"$temperature K",
            "meter-temperature")
        )
        case Status.Custom(color, _) => Seq(
          "Mode" -> value("Color"),
          "Color" -> colorValue(color)
        )
        case Status.Defined.Static(scene, _) => Seq(
          "Mode" -> value("Scene"),
          "Scene" -> sceneValue(scene)
        )
        case Status.Defined.Dynamic(scene, speed, _) => Seq(
          "Mode" -> value("Scene"),
          "Scene" -> sceneValue(scene),
          "Speed" -> meter(fraction(speed, Speed.Slowest, Speed.Fastest), s"$speed")
        )
      grid(rows :+ brightness)

  /**
   * Creates the rows that describe the device behind a light.
   *
   * @param light The light to describe.
   * @return The rows that describe the device.
   */
  private def device(light: Light): Node =
    def optional(text: Option[Any]): Node = text.fold(missing)(text => value(text.toString))
    grid(Seq(
      "IP address" -> optional(light.ipAddress),
      "Signal" -> light.signal.fold(missing)(signalValue),
      "Module" -> optional(light.module),
      "Firmware" -> optional(light.firmware),
      "Device type" -> optional(light.device),
      "Home" -> optional(light.home),
      "Room" -> optional(light.room),
      "Group" -> optional(light.group)
    ))

  /**
   * Creates a titled card.
   *
   * @param title   The title of the card.
   * @param content The content of the card.
   * @return The titled card.
   */
  private def card(title: String, content: Node): Node =
    new VBox:
      spacing = 12
      styleClass += "card"
      children = Seq(
        new Label(title.toUpperCase):
          styleClass += "card-title"
        ,
        content
      )

  /**
   * Creates a grid of labelled values.
   *
   * @param rows The labels and values to show.
   * @return The grid of labelled values.
   */
  private def grid(rows: Seq[(String, Node)]): Node =
    new GridPane:
      hgap = 24
      vgap = 10
      columnConstraints = Seq(
        new ColumnConstraints:
          minWidth = 110
        ,
        new ColumnConstraints:
          hgrow = Priority.Always
      )
      rows.zipWithIndex.foreach { case ((label, node), row) =>
        add(new Label(label):
          styleClass += "field-label"
        , 0, row)
        add(node, 1, row)
      }

  /**
   * Creates a value label.
   *
   * @param text The text of the value.
   * @return The value label.
   */
  private def value(text: String): Label =
    new Label(text):
      styleClass += "field-value"

  /** Creates the label shown in place of a value that is not known. */
  private def missing: Label =
    new Label("Unknown"):
      styleClass += "field-missing"

  /**
   * Creates an explanatory note.
   *
   * @param text The text of the note.
   * @return The note.
   */
  private def note(text: String): Label =
    new Label(text):
      styleClass += "note"
      wrapText = true

  /**
   * Creates a meter that shows a value within its range.
   *
   * @param position The position of the value within its range, from 0 to 1.
   * @param text     The text that describes the value.
   * @param variant  An additional style class for the meter.
   * @return The meter.
   */
  private def meter(position: Double, text: String, variant: String = "meter-default"): Node =
    val bar = new ProgressBar:
      progress = position
      maxWidth = Double.MaxValue
      hgrow = Priority.Always
      styleClass ++= Seq("meter", variant)
    new HBox:
      spacing = 12
      alignment = Pos.CenterLeft
      children = Seq(
        bar,
        new Label(text):
          prefWidth = 64
          minWidth = Region.USE_PREF_SIZE
          styleClass += "field-value"
      )

  /**
   * Creates a value that shows a custom color.
   *
   * @param color The color to show.
   * @return The value that shows the color.
   */
  private def colorValue(color: Color): Node =
    val components = Seq(
      s"R ${color.red}", s"G ${color.green}", s"B ${color.blue}", s"C ${color.cool}", s"W ${color.warm}"
    ).mkString("  ")
    new HBox:
      spacing = 10
      alignment = Pos.CenterLeft
      children = Seq(
        new Region:
          minWidth = 18
          minHeight = 18
          styleClass += "chip"
          style = s"-fx-background-color: ${hex(blend(color))};"
        ,
        value(f"#${color.red}%02X${color.green}%02X${color.blue}%02X"),
        new Label(components):
          styleClass += "field-detail"
      )

  /**
   * Creates a value that shows a scene.
   *
   * @param shown The scene to show.
   * @return The value that shows the scene.
   */
  private def sceneValue(shown: Scene): Node =
    new HBox:
      spacing = 10
      alignment = Pos.CenterLeft
      children = Seq(
        value(shown.name),
        new Label(if shown.isStatic then "Static" else "Dynamic"):
          styleClass ++= Seq("pill", if shown.isStatic then "pill-static" else "pill-dynamic")
      )

  /**
   * Creates a value that shows a signal strength.
   *
   * @param signal The signal strength to show.
   * @return The value that shows the signal strength.
   */
  private def signalValue(signal: Signal): Node =
    val strength = signal match
      case Signal.Good => 3
      case Signal.Fair => 2
      case Signal.Poor => 1
    val bars = (1 to 3).map { level =>
      new Region:
        minWidth = 5
        maxWidth = 5
        minHeight = 4 + level * 4
        maxHeight = 4 + level * 4
        styleClass ++= Seq("signal-bar", if level <= strength then s"signal-${signal.toString.toLowerCase}" else "signal-off")
    }
    new HBox:
      spacing = 10
      alignment = Pos.CenterLeft
      children = Seq(
        new HBox:
          spacing = 2
          alignment = Pos.BottomLeft
          children = bars
        ,
        value(signal.toString)
      )

  /**
   * Returns the position of a value within a range.
   *
   * @param value   The value.
   * @param minimum The bottom of the range.
   * @param maximum The top of the range.
   * @return The position of the value within the range, from 0 to 1.
   */
  private def fraction(value: Int, minimum: Int, maximum: Int): Double =
    ((value - minimum).toDouble / (maximum - minimum)).max(0).min(1)

  /**
   * Formats a MAC address as colon-separated pairs of upper case digits.
   *
   * @param macAddress The MAC address to format.
   * @return The formatted MAC address.
   */
  private def formatMac(macAddress: String): String =
    macAddress.toUpperCase.grouped(2).mkString(":")

  /**
   * Approximates the color of white light at a temperature.
   *
   * @param temperature The temperature in kelvin.
   * @return The approximate color of the light.
   */
  private def kelvin(temperature: Int): Paint =
    val t = temperature / 100.0
    val red = if t <= 66 then 255.0 else 329.698727446 * math.pow(t - 60, -0.1332047592)
    val green =
      if t <= 66 then 99.4708025861 * math.log(t) - 161.1195681661
      else 288.1221695283 * math.pow(t - 60, -0.0755148492)
    val blue = if t >= 66 then 255.0 else if t <= 19 then 0.0 else 138.5177312231 * math.log(t - 10) - 305.0447927307
    rgb(red, green, blue)

  /**
   * Approximates the color of a custom color, including its white components.
   *
   * @param color The custom color.
   * @return The approximate color of the light.
   */
  private def blend(color: Color): Paint =
    def channel(base: Int, cool: Int, warm: Int): Double =
      base + color.cool * cool / 255.0 + color.warm * warm / 255.0
    rgb(
      channel(color.red, CoolWhite._1, WarmWhite._1),
      channel(color.green, CoolWhite._2, WarmWhite._2),
      channel(color.blue, CoolWhite._3, WarmWhite._3)
    )

  /**
   * Creates an opaque color from channels that may be out of range.
   *
   * @param red   The red channel.
   * @param green The green channel.
   * @param blue  The blue channel.
   * @return The color with each channel clamped to 0 - 255.
   */
  private def rgb(red: Double, green: Double, blue: Double): Paint =
    def clamp(channel: Double): Int = channel.round.toInt.max(0).min(255)
    Paint.rgb(clamp(red), clamp(green), clamp(blue))

  /**
   * Formats a color as a CSS hex color.
   *
   * @param color The color to format.
   * @return The CSS hex color.
   */
  private def hex(color: Paint): String =
    f"#${(color.red * 255).round}%02x${(color.green * 255).round}%02x${(color.blue * 255).round}%02x"
