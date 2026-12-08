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

import scala.io.Source
import scala.util.Using

import scalafx.beans.property.ObjectProperty
import scalafx.geometry.{Insets, Pos}
import scalafx.scene.{Cursor, Node}
import scalafx.scene.control.{Button, ContentDisplay, Label, ProgressBar, ScrollPane}
import scalafx.scene.effect.DropShadow
import scalafx.scene.input.MouseButton
import scalafx.scene.layout.{HBox, Priority, Region, StackPane, TilePane, VBox}
import scalafx.scene.paint.{Color as Paint, CycleMethod, LinearGradient, Stop}
import scalafx.scene.shape.{Circle, SVGPath}
import scalafx.scene.text.TextAlignment

import model.{Brightness, Light, MacAddress, Scene, Signal, Speed, Status, Temperature, Update}

/**
 * A view that displays all the information about a light.
 *
 * The view's nodes are built once. The light being shown is held in the [[light]] property and its name in the
 * [[name]] property. Either can be set directly or bound to another property, and the nodes are updated in place
 * whenever they change. A named light is titled with its name, otherwise with its MAC address. The light's status is
 * shown in the same card, below the title and separated from it by a divider. Its device fields are shown elsewhere,
 * by a [[DeviceView]].
 *
 * @param changes      The function to call when this view is changed by the user.
 * @param initialName  The name of the light to show initially, if it has one.
 * @param initialLight The light to show initially, if any.
 */
class LightView(
  changes: (MacAddress, Update) => Unit,
  initialName: Option[String] = None,
  initialLight: Option[Light] = None
) extends ScrollPane:

  import LightView.*
  import Theme.{Gutter, Spacing, styled}

  /** The light this view shows, or none to show a placeholder. */
  val light: ObjectProperty[Option[Light]] = ObjectProperty(this, "light", initialLight)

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

  /** The badge shown in place of the toggle when the light is unreachable. */
  private val badge = new Label("Unreachable"):
    styleClass ++= Seq("badge", "badge-unreachable")
    managed <== visible

  /** The thumb of the toggle, which sits on the right when the light is on and on the left when it is off. */
  private val thumb = new Region:
    minWidth = 18
    maxWidth = 18
    minHeight = 18
    maxHeight = 18
    styleClass += "toggle-thumb"

  /** The toggle that shows whether a reachable light is on or off, and switches it the other way when clicked. */
  private val toggle = new StackPane:
    minWidth = 44
    maxWidth = 44
    minHeight = 24
    maxHeight = 24
    cursor = Cursor.Hand
    managed <== visible
    children = Seq(thumb)
    onMouseClicked = event => if event.getButton == MouseButton.Primary.delegate then switch()

  /** Explains why a light that isn't on has no settings. */
  private val note = new Label:
    styleClass += "note"
    wrapText = true
    managed <== visible

  /** The temperature of white light. */
  private val temperature = Meter("meter-temperature")

  /** The speed of a dynamic scene. */
  private val speed = Meter()

  /** The brightness of the light. */
  private val brightness = Meter()

  /** The row that shows the temperature of white light. */
  private val temperatureRow = row("Temperature", temperature)

  /** The row that shows the speed of a dynamic scene. */
  private val speedRow = row("Speed", speed)

  /** The row that shows the brightness of a light that is on. */
  private val brightnessRow = row("Brightness", brightness)

  /** Every scene button, by the scene it shows. */
  private val sceneButtons: Map[Scene, Button] =
    (Scene.Static.values.toSeq ++ Scene.Dynamic.values).map(scene => scene -> sceneButton(scene)).toMap

  /** The editor that shows a custom color. */
  private val colorEditor = ColorEditor()

  /** The tab that shows white light. */
  private val whiteTab = TabBar.Tab("White")

  /** The tab that lists the static scenes. */
  private val staticTab = TabBar.Tab("Static")

  /** The tab that lists the dynamic scenes. */
  private val dynamicTab = TabBar.Tab("Dynamic")

  /** The tab that shows a custom color. */
  private val colorTab = TabBar.Tab("Color")

  /** The headers of the mode tabs, which select the body shown below them. */
  private val modeTabs = TabBar(whiteTab, colorTab, staticTab, dynamicTab)

  /** The mode tab that shows the status last shown, or none if the light wasn't on. */
  private var statusTab: Option[TabBar.Tab] = None

  /** The mode tabs that show the white light, color or scene of a light that is on. */
  private val modes = new VBox:
    spacing = Gutter
    managed <== visible
    children = Seq(
      modeTabs,
      new StackPane:
        alignment = Pos.TopLeft
        children = Seq(
          TabBar.body(whiteTab, temperatureRow),
          TabBar.body(colorTab, colorEditor),
          TabBar.body(staticTab,
            column(StaticGroups.map((heading, scenes) => sceneGroup(heading, scenes.map(sceneButtons)))*)),
          TabBar.body(dynamicTab, column(speedRow, sceneGrid(Scene.Dynamic.values.toSeq.map(sceneButtons))))
        )
    )

  /** The bars that show the signal strength, weakest first. */
  private val signalBars = (1 to 3).map: level =>
    new Region:
      minWidth = 5
      maxWidth = 5
      minHeight = 4 + level * 4
      maxHeight = 4 + level * 4

  /** Every node of the status that is shown or hidden depending on the light's mode. */
  private val statusNodes = Seq(note, brightnessRow, modes)

  /** The prompt shown when there is no light. */
  private val placeholder = new VBox:
    alignment = Pos.Center
    styleClass += "placeholder"
    managed <== visible
    children = Seq(styled("placeholder-title", "No light selected"),
      styled("placeholder-text", "Choose a light from the list to see its details."))

  /** The details shown when there is a light: a card with the title above a divider and the status below it. */
  private val details = new VBox:
    padding = Insets(24)
    managed <== visible
    children = Seq(new VBox:
      spacing = Gutter
      styleClass += "card"
      children = Seq(
        new HBox:
          spacing = Gutter
          alignment = Pos.CenterLeft
          children = Seq(
            new StackPane:
              minWidth = 72
              minHeight = 72
              children = Seq(swatch)
            ,
            new StackPane:
              alignment = Pos.CenterLeft
              hgrow = Priority.Always
              children = Seq(title)
            ,
            new VBox:
              alignment = Pos.Center
              padding = Insets(6, 0, 6, 0)
              children = Seq(
                badge,
                toggle,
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
        new Region:
          minHeight = 1
          maxHeight = 1
          styleClass += "divider"
        ,
        column(statusNodes*)
      )
    )

  fitToWidth = true
  styleClass ++= Seq(Theme.StyleClass, "light-view")
  stylesheets ++= Seq(Theme.Stylesheet, Stylesheet)
  content = new StackPane:
    alignment = Pos.TopCenter
    children = Seq(placeholder, details)
  light.onChange((_, previous, current) => show(current, previous.map(_.macAddress) != current.map(_.macAddress)))
  name.onChange((_, _, _) => show(light.value, switched = false))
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
    current.foreach: shown =>
      title.text = name.value.getOrElse(Theme.display(shown.macAddress))
      showStatus(shown.status, switched)
      showSignal(shown.signal)

  /**
   * Asks for the light being shown to be switched to the opposite of its current state, if that state is known.
   *
   * The toggle is not changed here. It moves once the light's new status is shown.
   */
  private def switch(): Unit =
    light.value.foreach: shown =>
      shown.status.foreach: status =>
        changes(shown.macAddress, Update.Enabled(!status.isInstanceOf[Status.Enabled]))

  /**
   * Updates the toggle or badge, the swatch and the status to show the status of a light.
   *
   * The temperature, the speed of a dynamic scene and the color editor show the light's values, if it has them. A
   * meter whose value the light doesn't have is cleared, while the color editor shows plain white when switching to a
   * light that doesn't have a custom color. The scene button of the light's scene, if it has one, appears pressed.
   * The mode tab that shows the status is selected when switching to a light that is on, and when the light's mode
   * changes, such as from white light to a scene or after it is switched on. Otherwise the selected tab is left alone,
   * so an update that only changes the brightness or a value within the same mode doesn't move the user off a tab
   * they chose.
   *
   * @param status   The status of the light, if known.
   * @param switched Whether this view has switched to a different light, rather than updated the same one.
   */
  private def showStatus(status: Option[Status], switched: Boolean): Unit =
    val on = status.exists(_.isInstanceOf[Status.Enabled])
    swatch.fill = fill(status)
    glow.color = shine(status)
    swatch.effect.value = if on then glow.delegate else null
    swatch.styleClass = "swatch" +: Option.when(status.isEmpty)("swatch-unknown").toSeq
    badge.visible = status.isEmpty
    toggle.visible = status.isDefined
    toggle.alignment = if on then Pos.CenterRight else Pos.CenterLeft
    toggle.styleClass = Seq("toggle", if on then "toggle-on" else "toggle-off")
    status match
      case None =>
        note.text = "This light is not responding, so its status is unknown."
        statusTab = None
        display(note)
      case Some(Status.Disabled) =>
        note.text = "This light is switched off."
        statusTab = None
        display(note)
      case Some(enabled: Status.Enabled) =>
        brightness.show(fraction(enabled.brightness, Brightness.Dimmest, Brightness.Brightest), enabled.brightness.toString, "%")
        temperature.clear()
        speed.clear()
        if switched then colorEditor.reset()
        val (tab, active) = enabled match
          case Status.White(kelvin, _) =>
            temperature.show(fraction(kelvin, Temperature.Warmest, Temperature.Coolest), kelvin.toString, "K")
            (whiteTab, None)
          case Status.Custom(color, _) =>
            colorEditor.show(color)
            (colorTab, None)
          case Status.Defined.Static(scene, _) =>
            (staticTab, Some(scene))
          case Status.Defined.Dynamic(scene, sceneSpeed, _) =>
            speed.show(fraction(sceneSpeed, Speed.Slowest, Speed.Fastest), sceneSpeed.toString)
            (dynamicTab, Some(scene))
        sceneButtons.foreach: (scene, button) =>
          button.styleClass = "scene-button" +: Option.when(active.contains(scene))("scene-button-active").toSeq
        if switched || !statusTab.contains(tab) then modeTabs.select(tab)
        statusTab = Some(tab)
        display(brightnessRow, modes)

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
   * Shows only the specified nodes of the status.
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

  /** The pattern that finds the path data in an icon's SVG file. */
  private val IconPath = """\sd="([^"]+)"""".r

  /**
   * The static scenes in the groups they are shown in, each with its heading. Any static scene that isn't listed is
   * shown in a final "Other" group, so none is ever left out.
   */
  private val StaticGroups: Seq[(String, Seq[Scene.Static])] =
    import Scene.Static.*
    val listed = Seq(
      "White" -> Seq(WarmWhite, Daylight, CoolWhite),
      "Functional" -> Seq(NightLight, Cozy, TrueColors, Relax, Focus, TVTime, PlantGrowth)
    )
    val others = values.toSeq.filterNot(listed.flatMap(_._2).contains)
    listed ++ Option.when(others.nonEmpty)("Other" -> others)

  /** The space between the heading of a group of scenes and its buttons, which is less than the gutter between groups. */
  private val GroupSpacing = Theme.Spacing / 2

  /** The color of a light that is reachable but switched off. */
  private val OffColor = Paint.rgb(58, 62, 70)

  /** The colors a dynamic scene is drawn with. */
  private val DynamicColors = List(Paint.web("#ff7eb3"), Paint.web("#7afcff"), Paint.web("#feff9c"))

  /**
   * A bar that shows a value within its range, followed by a caption, with room above and below it.
   *
   * @param variant The style class that colors the bar.
   */
  private class Meter(variant: String = "meter-default") extends HBox:

    /** The bar that shows the value. */
    private val bar = new ProgressBar:
      maxWidth = Double.MaxValue
      hgrow = Priority.Always
      styleClass ++= Seq("meter", variant)

    /** The number that describes the value. */
    private val number = new Label:
      styleClass += "field-value"

    /**
     * The unit of the number, which is not bold: the bold "%" of the system font is drawn cut off on the right.
     */
    private val unit = new Label:
      styleClass += "meter-unit"

    /** The caption that describes the value: its number followed by its unit. */
    private val caption = new HBox:
      spacing = 2
      prefWidth = 64
      minWidth = Region.UsePrefSize
      alignment = Pos.BaselineLeft
      children = Seq(number, unit)

    spacing = Theme.Spacing
    padding = Insets(10, 0, 10, 0)
    alignment = Pos.CenterLeft
    children = Seq(bar, caption)

    /**
     * Shows a value.
     *
     * @param position The position of the value within its range, from 0 to 1.
     * @param amount   The number that describes the value.
     * @param units    The unit of the number, if it has one.
     */
    def show(position: Double, amount: String, units: String = ""): Unit =
      disable = false
      bar.progress = position
      number.text = amount
      unit.text = units

    /** Shows that there is no value, by emptying and dimming the bar. */
    def clear(): Unit =
      disable = true
      bar.progress = 0
      number.text = "—"
      unit.text = ""

  /**
   * Stacks sections in a column, separated by the gutter.
   *
   * @param nodes The sections to stack.
   * @return The column of sections.
   */
  private def column(nodes: Node*): VBox =
    new VBox:
      spacing = Theme.Gutter
      children = nodes

  /**
   * Creates a row that labels a value, which is removed from the layout while it is hidden.
   *
   * @param name  The name of the value.
   * @param value The node that shows the value.
   * @return The row.
   */
  private def row(name: String, value: Node): HBox =
    new HBox:
      spacing = Theme.Gutter
      alignment = Pos.CenterLeft
      managed <== visible
      children = Seq(
        new Label(name):
          minWidth = Theme.LabelWidth
          prefWidth = Theme.LabelWidth
          styleClass += "field-label"
        ,
        value
      )
      HBox.setHgrow(value, Priority.Always)

  /**
   * Creates a group of scene buttons: a heading above a grid of the buttons.
   *
   * @param heading The heading of the group.
   * @param buttons The scene buttons, in order.
   * @return The group.
   */
  private def sceneGroup(heading: String, buttons: Seq[Button]): VBox =
    new VBox:
      spacing = GroupSpacing
      children = Seq(Theme.styled("group-heading", heading), sceneGrid(buttons))

  /**
   * Lays out scene buttons in a grid of equally sized cells that wraps to the available width.
   *
   * @param buttons The scene buttons, in order.
   * @return The grid.
   */
  private def sceneGrid(buttons: Seq[Button]): TilePane =
    new TilePane:
      hgap = Theme.Spacing
      vgap = Theme.Spacing
      prefTileWidth = 92
      prefTileHeight = 92
      prefColumns = 5
      children = buttons

  /**
   * Returns the name of the Material Symbols Light icon that represents a scene.
   *
   * Every scene has its own icon. There is no icon for 10, so the tenth user scene is shown as 0, like the key that
   * stands for 10 on a number row.
   *
   * @param scene The scene to represent.
   * @return The name of the icon, as used in its file name.
   */
  private def iconName(scene: Scene): String = scene match
    case static: Scene.Static => static match
      case Scene.Static.Cozy => "weekend"
      case Scene.Static.WarmWhite => "wb-incandescent"
      case Scene.Static.Daylight => "wb-sunny"
      case Scene.Static.CoolWhite => "wb-iridescent"
      case Scene.Static.NightLight => "nightlight"
      case Scene.Static.Focus => "center-focus-strong"
      case Scene.Static.Relax => "self-improvement"
      case Scene.Static.TrueColors => "palette"
      case Scene.Static.TVTime => "tv"
      case Scene.Static.PlantGrowth => "potted-plant"
      case Scene.Static.White => "lightbulb-2"
      case Scene.Static.Rhythm => "music-note"
    case dynamic: Scene.Dynamic => dynamic match
      case Scene.Dynamic.Ocean => "waves"
      case Scene.Dynamic.Romance => "favorite"
      case Scene.Dynamic.Sunset => "wb-twilight"
      case Scene.Dynamic.Party => "celebration"
      case Scene.Dynamic.Fireplace => "fireplace"
      case Scene.Dynamic.Forest => "forest"
      case Scene.Dynamic.PastelColors => "brush"
      case Scene.Dynamic.WakeUp => "alarm-on"
      case Scene.Dynamic.Bedtime => "bed"
      case Scene.Dynamic.Spring => "local-florist"
      case Scene.Dynamic.Summer => "beach-access"
      case Scene.Dynamic.Fall => "eco"
      case Scene.Dynamic.DeepDive => "scuba-diving"
      case Scene.Dynamic.Jungle => "emoji-nature"
      case Scene.Dynamic.Mojito => "local-bar"
      case Scene.Dynamic.Club => "nightlife"
      case Scene.Dynamic.Christmas => "featured-seasonal-and-gifts"
      case Scene.Dynamic.Halloween => "skull"
      case Scene.Dynamic.Candlelight => "candle"
      case Scene.Dynamic.GoldenWhite => "brightness-high"
      case Scene.Dynamic.Pulse => "ecg-heart"
      case Scene.Dynamic.Steampunk => "manufacturing"
      case Scene.Dynamic.Diwali => "festival"
      case Scene.Dynamic.Alarm => "notifications-active"
      case Scene.Dynamic.SnowySky => "weather-snowy"
      case Scene.Dynamic.User1 => "counter-1"
      case Scene.Dynamic.User2 => "counter-2"
      case Scene.Dynamic.User3 => "counter-3"
      case Scene.Dynamic.User4 => "counter-4"
      case Scene.Dynamic.User5 => "counter-5"
      case Scene.Dynamic.User6 => "counter-6"
      case Scene.Dynamic.User7 => "counter-7"
      case Scene.Dynamic.User8 => "counter-8"
      case Scene.Dynamic.User9 => "counter-9"
      case Scene.Dynamic.User10 => "counter-0"

  /**
   * Reads the path of the icon that represents a scene from its SVG file in the `icons` folder.
   *
   * @param scene The scene to represent.
   * @return The path data of the icon.
   */
  private def iconPath(scene: Scene): String =
    val file = s"icons/material-symbols-light--${iconName(scene)}.svg"
    Using.resource(Source.fromURL(getClass.getResource(file), "UTF-8")): source =>
      IconPath.findFirstMatchIn(source.mkString).fold("")(_.group(1))

  /**
   * Creates a button that shows a scene with its icon above its name. It does nothing when pressed.
   *
   * @param scene The scene to show.
   * @return The button.
   */
  private def sceneButton(scene: Scene): Button =
    val icon = iconPath(scene)
    new Button(scene.name):
      graphic = new SVGPath:
        content = icon
        styleClass += "scene-icon"
      contentDisplay = ContentDisplay.Top
      wrapText = true
      alignment = Pos.Center
      textAlignment = TextAlignment.Center
      maxWidth = Double.MaxValue
      maxHeight = Double.MaxValue
      styleClass = Seq("scene-button")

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
    case Some(Status.Custom(color, _)) => Theme.blend(color.red, color.green, color.blue, color.cool, color.warm)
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
    Theme.rgb(red, green, blue)
