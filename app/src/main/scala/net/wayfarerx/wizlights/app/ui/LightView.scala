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
import scalafx.scene.Node
import scalafx.scene.control.{Label, ProgressBar, ScrollPane}
import scalafx.scene.effect.DropShadow
import scalafx.scene.layout.{HBox, Priority, Region, StackPane, VBox}
import scalafx.scene.paint.{Color as Paint, CycleMethod, LinearGradient, Stop}
import scalafx.scene.shape.Circle

import model.{Brightness, Color, Light, Scene, Signal, Speed, Status, Temperature}

/**
 * A view that displays all the information about a light.
 *
 * The view's nodes are built once. The light being shown is held in the [[light]] property and its name in the
 * [[name]] property. Either can be set directly or bound to another property, and the nodes are updated in place
 * whenever they change. A named light is titled with its name, with its IP address followed by its MAC address
 * below. Otherwise it is titled with its MAC address. The MAC address is also always listed with the device fields.
 *
 * @param initial     The light to show initially, if any.
 * @param initialName The name of the light to show initially, if it has one.
 */
class LightView(initial: Option[Light] = None, initialName: Option[String] = None) extends ScrollPane:

  import LightView.*

  /** The light this view shows, or none to show a placeholder. */
  val light: ObjectProperty[Option[Light]] = ObjectProperty(this, "light", initial)

  /** The name the user gave the light this view shows, or none if it has no name. */
  val name: ObjectProperty[Option[String]] = ObjectProperty(this, "name", initialName)

  /** The glow around the swatch of a light that is on. */
  private val glow = new DropShadow:
    radius = 28
    spread = 0.25

  /** The swatch that shows roughly what the light looks like. */
  private val swatch = new Circle:
    radius = 30

  /** The name of the light, or its MAC address if it has no name. */
  private val title = styled("title")

  /** The IP address of the light, followed by its MAC address if it has a name. */
  private val subtitle = styled("subtitle")

  /** Whether the light is on, off or unreachable. */
  private val badge = styled("badge")

  /** Explains why a light that isn't on has no settings. */
  private val note = new Label:
    styleClass += "note"
    wrapText = true
    managed <== visible

  /** The mode the light is in. */
  private val mode = styled("field-value")

  /** The temperature of white light. */
  private val temperature = Meter("meter-temperature")

  /** A chip that shows a custom color. */
  private val chip = new Region:
    minWidth = 18
    minHeight = 18
    styleClass += "chip"

  /** The hex code of a custom color. */
  private val hex = styled("field-value")

  /** The components of a custom color. */
  private val components = styled("field-detail")

  /** The name of a scene. */
  private val sceneName = styled("field-value")

  /** Whether a scene is static or dynamic. */
  private val sceneKind = styled("pill")

  /** The speed of a dynamic scene. */
  private val speed = Meter()

  /** The brightness of the light. */
  private val brightness = Meter()

  /** The bars that show the signal strength, weakest first. */
  private val signalBars = (1 to 3).map: level =>
    new Region:
      minWidth = 5
      maxWidth = 5
      minHeight = 4 + level * 4
      maxHeight = 4 + level * 4

  /** The MAC address of the light. */
  private val macAddress = styled("field-value")

  /** The device fields, each of which shows a value or that it is unknown. */
  private val ipAddress, module, firmware, deviceType, home, room, group = styled("field-missing")

  /** The row that shows the mode of a light that is on. */
  private val modeRow = row("Mode", mode)

  /** The row that shows the temperature of white light. */
  private val temperatureRow = row("Temperature", temperature)

  /** The row that shows a custom color. */
  private val colorRow = row("Color", side(chip, hex, components))

  /** The row that shows a scene. */
  private val sceneRow = row("Scene", side(sceneName, sceneKind))

  /** The row that shows the speed of a dynamic scene. */
  private val speedRow = row("Speed", speed)

  /** The row that shows the brightness of a light that is on. */
  private val brightnessRow = row("Brightness", brightness)

  /** Every node of the status card that is shown or hidden depending on the light's mode. */
  private val statusNodes = Seq(note, modeRow, temperatureRow, colorRow, sceneRow, speedRow, brightnessRow)

  /** The prompt shown when there is no light. */
  private val placeholder = new VBox:
    alignment = Pos.Center
    styleClass += "placeholder"
    managed <== visible
    children = Seq(styled("placeholder-title", "No light selected"),
      styled("placeholder-text", "Choose a light from the list to see its details."))

  /** The details shown when there is a light. */
  private val details = new VBox:
    spacing = 16
    padding = Insets(24)
    managed <== visible
    children = Seq(
      new HBox:
        spacing = 20
        alignment = Pos.CenterLeft
        styleClass += "card"
        children = Seq(
          new StackPane:
            minWidth = 72
            minHeight = 72
            children = Seq(swatch)
          ,
          new VBox:
            spacing = 4
            hgrow = Priority.Always
            children = Seq(title, subtitle)
          ,
          new VBox:
            alignment = Pos.Center
            padding = Insets(6, 0, 6, 0)
            children = Seq(
              badge,
              new Region:
                minHeight = 10
                vgrow = Priority.Always
              ,
              new HBox:
                spacing = 2
                alignment = Pos.BottomCenter
                children = signalBars
            )
        )
      ,
      card("Status", statusNodes*),
      card("Device",
        row("IP address", ipAddress),
        row("MAC address", macAddress),
        row("Module", module),
        row("Firmware", firmware),
        row("Device type", deviceType),
        row("Home", home),
        row("Room", room),
        row("Group", group))
    )

  fitToWidth = true
  styleClass += "light-view"
  stylesheets += Stylesheet
  content = new StackPane:
    alignment = Pos.TopCenter
    children = Seq(placeholder, details)
  light.onChange((_, _, current) => show(current))
  name.onChange((_, _, _) => show(light.value))
  show(initial)

  /**
   * Updates this view to show a light.
   *
   * @param current The light to show, if any.
   */
  private def show(current: Option[Light]): Unit =
    placeholder.visible = current.isEmpty
    details.visible = current.isDefined
    current.foreach: shown =>
      val mac = shown.macAddress.toUpperCase.grouped(2).mkString(":")
      val address = shown.ipAddress.fold("No known address")(address => address)
      title.text = name.value.getOrElse(mac)
      subtitle.text = name.value.fold(address)(_ => s"$address  ·  $mac")
      macAddress.text = mac
      showStatus(shown.status)
      showSignal(shown.signal)
      showField(ipAddress, shown.ipAddress)
      showField(module, shown.module)
      showField(firmware, shown.firmware)
      showField(deviceType, shown.device)
      showField(home, shown.home)
      showField(room, shown.room)
      showField(group, shown.group)

  /**
   * Updates the badge, the swatch and the status card to show the status of a light.
   *
   * @param status The status of the light, if known.
   */
  private def showStatus(status: Option[Status]): Unit =
    swatch.fill = fill(status)
    glow.color = shine(status)
    swatch.effect.value = if status.exists(_.isInstanceOf[Status.Enabled]) then glow.delegate else null
    swatch.styleClass = "swatch" +: Option.when(status.isEmpty)("swatch-unknown").toSeq
    status match
      case None =>
        badge.text = "Unreachable"
        badge.styleClass = Seq("badge", "badge-unreachable")
        note.text = "This light is not responding, so its status is unknown."
        display(note)
      case Some(Status.Disabled) =>
        badge.text = "Off"
        badge.styleClass = Seq("badge", "badge-off")
        note.text = "This light is switched off."
        display(note)
      case Some(enabled: Status.Enabled) =>
        badge.text = "On"
        badge.styleClass = Seq("badge", "badge-on")
        brightness.show(fraction(enabled.brightness, Brightness.Dimmest, Brightness.Brightest), s"${enabled.brightness}%")
        enabled match
          case Status.White(kelvin, _) =>
            mode.text = "White"
            temperature.show(fraction(kelvin, Temperature.Warmest, Temperature.Coolest), s"$kelvin K")
            display(modeRow, temperatureRow, brightnessRow)
          case Status.Custom(color, _) =>
            mode.text = "Color"
            chip.style = s"-fx-background-color: ${hexOf(blend(color))};"
            hex.text = f"#${color.red}%02X${color.green}%02X${color.blue}%02X"
            components.text = s"R ${color.red}  G ${color.green}  B ${color.blue}  C ${color.cool}  W ${color.warm}"
            display(modeRow, colorRow, brightnessRow)
          case Status.Defined.Static(scene, _) =>
            mode.text = "Scene"
            showScene(scene)
            display(modeRow, sceneRow, brightnessRow)
          case Status.Defined.Dynamic(scene, sceneSpeed, _) =>
            mode.text = "Scene"
            showScene(scene)
            speed.show(fraction(sceneSpeed, Speed.Slowest, Speed.Fastest), sceneSpeed.toString)
            display(modeRow, sceneRow, speedRow, brightnessRow)

  /**
   * Updates the scene row to show a scene.
   *
   * @param scene The scene to show.
   */
  private def showScene(scene: Scene): Unit =
    sceneName.text = scene.name
    sceneKind.text = if scene.isStatic then "Static" else "Dynamic"
    sceneKind.styleClass = Seq("pill", if scene.isStatic then "pill-static" else "pill-dynamic")

  /**
   * Updates the signal bars to show a signal strength.
   *
   * @param signal The signal strength, if known.
   */
  private def showSignal(signal: Option[Signal]): Unit =
    val strength = signal.fold(0):
      case Signal.Good => 3
      case Signal.Fair => 2
      case Signal.Poor => 1
    val lit = signal.fold("signal-off")(signal => s"signal-${signal.toString.toLowerCase}")
    signalBars.zipWithIndex.foreach: (bar, index) =>
      bar.styleClass = Seq("signal-bar", if index < strength then lit else "signal-off")

  /**
   * Updates a device field to show a value, or that the value is unknown.
   *
   * @param field The label of the field.
   * @param value The value of the field, if known.
   */
  private def showField(field: Label, value: Option[Any]): Unit =
    field.text = value.fold("Unknown")(_.toString)
    field.styleClass = Seq(if value.isDefined then "field-value" else "field-missing")

  /**
   * Shows only the specified nodes of the status card.
   *
   * @param shown The nodes to show.
   */
  private def display(shown: Node*): Unit =
    statusNodes.foreach(node => node.visible = shown.contains(node))

/**
 * Definitions associated with light views.
 */
object LightView:

  /** The stylesheet that styles light views. */
  private val Stylesheet = getClass.getResource("LightView.css").toExternalForm

  /** The color of a light that is reachable but switched off. */
  private val OffColor = Paint.rgb(58, 62, 70)

  /** The colors a dynamic scene is drawn with. */
  private val DynamicColors = List(Paint.web("#ff7eb3"), Paint.web("#7afcff"), Paint.web("#feff9c"))

  /** The cool white component of custom colors. */
  private val CoolWhite = (201, 226, 255)

  /** The warm white component of custom colors. */
  private val WarmWhite = (255, 147, 44)

  /**
   * A bar that shows a value within its range, followed by a caption.
   *
   * @param variant The style class that colors the bar.
   */
  private class Meter(variant: String = "meter-default") extends HBox:

    /** The bar that shows the value. */
    private val bar = new ProgressBar:
      maxWidth = Double.MaxValue
      hgrow = Priority.Always
      styleClass ++= Seq("meter", variant)

    /** The caption that describes the value. */
    private val caption = new Label:
      prefWidth = 64
      minWidth = Region.UsePrefSize
      styleClass += "field-value"

    spacing = 12
    alignment = Pos.CenterLeft
    children = Seq(bar, caption)

    /**
     * Shows a value.
     *
     * @param position The position of the value within its range, from 0 to 1.
     * @param text     The text that describes the value.
     */
    def show(position: Double, text: String): Unit =
      bar.progress = position
      caption.text = text

  /**
   * Creates a label with a style class.
   *
   * @param styleName The style class of the label.
   * @param text      The initial text of the label.
   * @return The label.
   */
  private def styled(styleName: String, text: String = ""): Label =
    new Label(text):
      styleClass += styleName

  /**
   * Creates a titled card.
   *
   * @param heading The heading of the card.
   * @param rows    The rows of the card.
   * @return The titled card.
   */
  private def card(heading: String, rows: Node*): VBox =
    new VBox:
      spacing = 12
      styleClass += "card"
      children = styled("card-title", heading.toUpperCase) +: new VBox:
        spacing = 10
        children = rows
      +: Nil

  /**
   * Creates a row that labels a value, which is removed from the layout while it is hidden.
   *
   * @param name  The name of the value.
   * @param value The node that shows the value.
   * @return The row.
   */
  private def row(name: String, value: Node): HBox =
    new HBox:
      spacing = 24
      alignment = Pos.CenterLeft
      managed <== visible
      children = Seq(
        new Label(name):
          minWidth = 110
          prefWidth = 110
          styleClass += "field-label"
        ,
        value
      )
      HBox.setHgrow(value, Priority.Always)

  /**
   * Lays out nodes side by side.
   *
   * @param nodes The nodes to lay out.
   * @return The line of nodes.
   */
  private def side(nodes: Node*): HBox =
    new HBox:
      spacing = 10
      alignment = Pos.CenterLeft
      children = nodes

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
   * Returns the color a light shines with.
   *
   * @param status The status of the light, if known.
   * @return The color the light shines with, which is transparent if it isn't on.
   */
  private def shine(status: Option[Status]): Paint = status match
    case Some(Status.White(temperature, _)) => kelvin(temperature)
    case Some(Status.Custom(color, _)) => blend(color)
    case Some(_: Status.Defined.Static) => kelvin(Temperature.Medium)
    case Some(_: Status.Defined.Dynamic) => DynamicColors.head
    case _ => Paint.Transparent

  /**
   * Returns the fill of the swatch for a light.
   *
   * @param status The status of the light, if known.
   * @return The fill of the swatch.
   */
  private def fill(status: Option[Status]): scalafx.scene.paint.Paint = status match
    case None => Paint.Transparent
    case Some(Status.Disabled) => OffColor
    case Some(_: Status.Defined.Dynamic) =>
      LinearGradient(0, 0, 1, 1, true, CycleMethod.NoCycle,
        DynamicColors.zipWithIndex.map((color, index) => Stop(index / (DynamicColors.size - 1.0), color)))
    case Some(_) => shine(status)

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
  private def hexOf(color: Paint): String =
    f"#${(color.red * 255).round}%02x${(color.green * 255).round}%02x${(color.blue * 255).round}%02x"
