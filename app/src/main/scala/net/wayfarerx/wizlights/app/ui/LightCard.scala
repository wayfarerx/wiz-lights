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

import scala.collection.mutable
import scala.io.Source
import scala.util.Using

import javafx.animation.PauseTransition
import javafx.scene.input.MouseEvent
import javafx.util.Duration as FxDuration

import scalafx.geometry.{Insets, Pos}
import scalafx.scene.{Cursor, Node}
import scalafx.scene.control.{Button, ContentDisplay, Label, Slider, Tooltip}
import scalafx.scene.effect.DropShadow
import scalafx.scene.input.MouseButton
import scalafx.scene.layout.{HBox, Pane, Priority, Region, StackPane, TilePane, VBox}
import scalafx.scene.paint.{Color as Paint, CycleMethod, LinearGradient, Stop}
import scalafx.scene.shape.{Circle, SVGPath}
import scalafx.scene.transform.Scale
import scalafx.scene.text.TextAlignment

import model.{Brightness, Color, Light, MacAddress, Scene, Signal, Speed, Status, Temperature, Update}

/**
 * A card that shows the status of one or more lights and lets the user control them together.
 *
 * The card's nodes are built once, and [[show]] updates them in place. At the top, a swatch shows roughly what the
 * lights look like, or, while every light that is on shows the same scene, that scene's icon in the colors of its
 * button, next to a heading, a toggle that switches them on and off, and, for a single light, its signal
 * strength. Below a divider, the brightness and the mode tabs show and set the lights' brightness, white light, custom
 * color, static scene or dynamic scene and its speed. Choosing a mode on one tab resets the others right away, so only
 * the chosen mode is ever shown as selected.
 *
 * When the lights disagree, each part of the card shows a value only if every light that is on agrees on it, and is
 * otherwise mixed: a slider shows a dash, no scene button appears pressed and the color editor shows plain white. The
 * toggle shows on if any light is on, so it switches them all off, and then all on again. Any control the user uses
 * is applied to every light, which makes them agree.
 *
 * The card shows each light only once, however many times it is given, so every change is sent to each light once.
 * Every change goes through a [[LightCard.Debouncer]] before it reaches `changes`, once for each light, so dragging a
 * slider sends a handful of updates to each light rather than one for every pixel it moves. The card is themed and
 * loads its own stylesheet, so it can be placed in any view.
 *
 * @param changes  The function to call with each change the user makes to a light, only ever through the debouncer.
 * @param onOpen   Called when the user double-clicks the emblem (the swatch or scene icon) or the heading, if anything
 *                 should happen then.
 * @param openHint The tooltip of the emblem and the heading when double-clicking them does something.
 */
final class LightCard(
  changes: (MacAddress, Update) => Unit,
  onOpen: Option[() => Unit] = None,
  openHint: String = ""
) extends VBox:

  import LightCard.*
  import Theme.{Gutter, scaled, styled}

  /** The filter every change the user makes goes through on its way to `changes`. */
  private val debouncer = Debouncer(changes)

  /** The lights the card shows, in the order they were first given, each only once. */
  private var lights: Seq[Light] = Seq.empty

  /** The glow around the swatch of lights that are on. */
  private val glow = new DropShadow:
    radius = scaled(28)
    spread = 0.25

  /** The swatch that shows roughly what the lights look like. */
  private val swatch = new Circle:
    radius = scaled(30)

  /** The place in the header that shows the swatch, or the icon of the lights' scene in its place. */
  private val emblem = new StackPane:
    minWidth = EmblemSize
    minHeight = EmblemSize
    children = Seq(swatch)

  /** The scene whose icon the emblem shows in place of the swatch, if any. */
  private var emblemScene: Option[Scene] = None

  /** The heading of the card. */
  private val heading = styled("title")

  /** The badge shown in place of the toggle when no light is reachable. */
  private val badge = new Label("Unreachable"):
    styleClass ++= Seq("badge", "badge-unreachable")
    managed <== visible

  /** The thumb of the toggle, which sits on the right when the lights are on and on the left when they are off. */
  private val thumb = new Region:
    minWidth = scaled(18)
    maxWidth = scaled(18)
    minHeight = scaled(18)
    maxHeight = scaled(18)
    styleClass += "toggle-thumb"

  /** The toggle that shows whether any light is on, and switches the lights the other way when clicked. */
  private val toggle = new StackPane:
    minWidth = scaled(44)
    maxWidth = scaled(44)
    minHeight = scaled(24)
    maxHeight = scaled(24)
    cursor = Cursor.Hand
    managed <== visible
    children = Seq(thumb)
    onMouseClicked = event => if event.getButton == MouseButton.Primary.delegate then switch()

  /** Explains why lights that aren't on have no settings. */
  private val note = new Label:
    styleClass += "note"
    wrapText = true
    managed <== visible

  /** The temperature of white light, which the user can drag to make the lights white at that temperature. */
  private val temperature =
    Level(Temperature.Warmest, Temperature.Coolest, "K", step = 100, "level-temperature")(
      chooseTemperature, debouncer.flush)

  /** The speed of a dynamic scene, which the user can drag while the lights show one. */
  private val speed =
    Level(Speed.Slowest, Speed.Fastest, "", step = 1, "level-speed")(
      change(Speed.from(_).map(Update.Speed(_))), debouncer.flush)

  /** The brightness of the lights, which the user can drag to change it. */
  private val brightness =
    Level(Brightness.Dimmest, Brightness.Brightest, "%", step = 1, "level-brightness")(
      change(Brightness.from(_).map(Update.Brightness(_))), debouncer.flush)

  /** The row that shows the temperature of white light. */
  private val temperatureRow = row("Temperature", temperature)

  /** The row that shows the speed of a dynamic scene. */
  private val speedRow = row("Speed", speed)

  /** The row that shows the brightness of lights that are on. */
  private val brightnessRow = row("Brightness", brightness)

  /** Every scene button, by the scene it shows, each of which chooses its scene when pressed. */
  private val sceneButtons: Map[Scene, Button] =
    (StaticGroups.flatMap(_._2) ++ ShownDynamic).map: scene =>
      val button = sceneButton(scene)
      button.onAction = _ => chooseScene(scene)
      scene -> button
    .toMap

  /** The editor that shows a custom color, and gives the lights the colors the user picks. */
  private val colorEditor = ColorEditor(chooseColor, debouncer.flush)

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

  /** The mode tab that shows the mode last shown, or none if the lights weren't on or didn't agree on a mode. */
  private var modeTab: Option[TabBar.Tab] = None

  /** The mode tabs that show the white light, color or scene of lights that are on. */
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
            column(StaticGroups.map((title, scenes) => sceneGroup(title, scenes.map(sceneButtons)))*)),
          TabBar.body(dynamicTab, column(speedRow, sceneGrid(ShownDynamic.map(sceneButtons))))
        )
    )

  /** The bars that show the signal strength of a single light, weakest first. */
  private val signalBars = (1 to 3).map: level =>
    new Region:
      minWidth = scaled(5)
      maxWidth = scaled(5)
      minHeight = scaled(4 + level * 4)
      maxHeight = scaled(4 + level * 4)

  /** The row of signal bars, which is only shown for a single light. */
  private val signal = new HBox:
    spacing = scaled(2)
    alignment = Pos.BottomCenter
    children = signalBars

  /** Every node of the status that is shown or hidden depending on the lights' mode. */
  private val statusNodes = Seq(note, brightnessRow, modes)

  spacing = Gutter
  styleClass ++= Seq(Theme.StyleClass, "light-card")
  stylesheets ++= Seq(Theme.Stylesheet, Stylesheet)
  children = Seq(
    new HBox:
      spacing = Gutter
      alignment = Pos.CenterLeft
      children = Seq(
        opener(emblem),
        new StackPane:
          alignment = Pos.CenterLeft
          hgrow = Priority.Always
          children = Seq(opener(heading))
        ,
        new VBox:
          alignment = Pos.Center
          padding = Insets(scaled(6), 0, scaled(6), 0)
          children = Seq(
            badge,
            toggle,
            new Region:
              minHeight = scaled(10)
              vgrow = Priority.Always
            ,
            signal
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

  /**
   * Shows lights on the card.
   *
   * @param title    The heading of the card.
   * @param shown    The lights to show and control, which must not be empty. Repeats of a light are ignored.
   * @param switched Whether the card has switched to different lights, rather than updated the same ones.
   */
  def show(title: String, shown: Seq[Light], switched: Boolean): Unit =
    lights = shown.distinctBy(_.macAddress)
    heading.text = title
    val single = lights.sizeIs == 1
    signal.visible = single
    if single then showSignal(lights.head.signal)
    showStatus(lights.flatMap(_.status), single, switched)

  /**
   * Makes a node open whatever [[onOpen]] opens when it is double-clicked with the primary button, if anything.
   *
   * @tparam N The type of node.
   * @param node The node that opens it.
   * @return The node.
   */
  private def opener[N <: Node](node: N): N =
    onOpen.foreach: open =>
      node.onMouseClicked = (event: MouseEvent) =>
        if event.getButton == MouseButton.Primary.delegate && event.getClickCount == 2 then open()
      Tooltip.install(node, Tooltip(openHint))
    node

  /**
   * Asks for the lights to be switched off if any is on, and otherwise on, if any of their states is known.
   *
   * The toggle is not changed here. It moves once the lights' new status is shown.
   */
  private def switch(): Unit =
    val statuses = lights.flatMap(_.status)
    if statuses.nonEmpty then submit(Update.Enabled(!statuses.exists(_.isInstanceOf[Status.Enabled])))

  /**
   * Makes the lights white at a temperature the user chose, and shows white light as their mode.
   *
   * @param kelvin The temperature the user chose.
   */
  private def chooseTemperature(kelvin: Int): Unit =
    Temperature.from(kelvin).foreach: valid =>
      submit(Update.Temperature(valid))
      select(Some(Selection.White(valid)))

  /**
   * Gives the lights a color the user chose, and shows that custom color as their mode.
   *
   * @param color The color the user chose.
   */
  private def chooseColor(color: Color): Unit =
    submit(Update.Color(color))
    select(Some(Selection.Custom(color)))

  /**
   * Sets the lights to a scene the user chose, and shows that scene as their mode.
   *
   * A dynamic scene keeps the speed the speed slider shows, if it shows one, and otherwise runs at the speed each light
   * chooses.
   *
   * @param scene The scene the user chose.
   */
  private def chooseScene(scene: Scene): Unit =
    val update = scene match
      case dynamic: Scene.Dynamic =>
        speed.value.flatMap(Speed.from(_).toOption).fold(Update.Scene(dynamic))(Update.Dynamic(dynamic, _))
      case static: Scene.Static => Update.Scene(static)
    submit(update)
    select(Some(Selection.Chosen(scene)))

  /**
   * Submits a change to every light the card shows to the debouncer.
   *
   * @param update The change to make.
   */
  private def submit(update: Update): Unit =
    lights.foreach(light => debouncer.submit(light.macAddress, update))

  /**
   * Returns a function that asks for the lights to be changed by the value a slider chose, if it is valid.
   *
   * @param update Makes the update for a chosen value, or explains why the value is invalid.
   * @return A function that submits the update for a chosen value to the debouncer.
   */
  private def change(update: Int => Either[String, Update]): Int => Unit = value =>
    update(value).foreach(submit)

  /**
   * Shows a mode as the only one selected, or that the lights don't agree on one, resetting the tabs of other modes.
   *
   * White light shows its temperature, a custom color is shown in the color editor, and a scene's button is the only
   * one that appears pressed. The tabs of the other modes are reset: the temperature shows no number, the color editor
   * shows plain white and no scene button appears pressed. When there is no mode, every tab is reset. The speed slider
   * is only enabled for a dynamic scene, and shows no number for any other mode. A slider or editor the user is
   * dragging is left alone.
   *
   * @param selection The mode to show, or none if the lights don't agree on one.
   */
  private def select(selection: Option[Selection]): Unit =
    val scene = selection.collect { case Selection.Chosen(chosen) => chosen }
    selection match
      case Some(Selection.White(kelvin)) => temperature.show(kelvin)
      case _ => temperature.clear()
    selection match
      case Some(Selection.Custom(color)) => colorEditor.show(color)
      case _ => colorEditor.reset()
    val dynamic = scene.exists(_.isInstanceOf[Scene.Dynamic])
    if !dynamic then speed.clear()
    speed.disable = !dynamic
    sceneButtons.foreach: (shown, button) =>
      Theme.restyle(button, "scene-button" +: Option.when(scene.contains(shown))("scene-button-active").toSeq*)
    showEmblem(scene)

  /**
   * Shows the icon of a scene in the emblem in place of the swatch, filled with the scene's colors as on its button,
   * or shows the swatch if there is no scene. The icon is only rebuilt when the scene changes.
   *
   * @param scene The scene to show, or none to show the swatch.
   */
  private def showEmblem(scene: Option[Scene]): Unit =
    if scene != emblemScene then
      emblemScene = scene
      emblem.children = scene.fold(Seq(swatch))(shown => Seq(sceneIcon(shown, EmblemSize)))

  /**
   * Updates the toggle or badge, the swatch and the status to show the statuses of the lights.
   *
   * Lights whose status isn't known are left out. If none is known, the card says the lights aren't responding, and
   * if none is on, it says they are switched off. Otherwise, the brightness, the mode and the speed of a dynamic scene
   * are each shown if every light that is on agrees on them, and are otherwise mixed. The mode is shown with
   * [[select]], so only that mode appears selected and the other tabs are reset. While a change the user made is
   * still held back by the debouncer for any of the lights, the parts of the status it will change are left as the
   * user set them, so a report sent before the change was made can't undo what the user sees.
   *
   * The mode tab that shows the mode is selected when switching to lights that are on, and when their mode changes,
   * such as from white light to a scene, or after they are switched on. Otherwise, the selected tab is left alone, so
   * an update that only changes the brightness or a value within the same mode doesn't move the user off a tab they
   * chose.
   *
   * @param statuses The known statuses of the lights.
   * @param single   Whether the card shows a single light.
   * @param switched Whether the card has switched to different lights, rather than updated the same ones.
   */
  private def showStatus(statuses: Seq[Status], single: Boolean, switched: Boolean): Unit =
    val enabled = statuses.collect { case on: Status.Enabled => on }
    val on = enabled.nonEmpty
    val paint = fill(statuses, enabled)
    if swatch.fill.value != paint.delegate then swatch.fill = paint
    val color = enabled.headOption.fold(Paint.Transparent)(shine)
    if glow.color.value != color.delegate then glow.color = color
    swatch.effect.value = if on then glow.delegate else null
    Theme.restyle(swatch, "swatch" +: Option.when(statuses.isEmpty)("swatch-unknown").toSeq*)
    badge.visible = statuses.isEmpty
    toggle.visible = statuses.nonEmpty
    toggle.alignment = if on then Pos.CenterRight else Pos.CenterLeft
    Theme.restyle(toggle, "toggle", if on then "toggle-on" else "toggle-off")
    if !on then showEmblem(None)
    if statuses.isEmpty then
      note.text =
        if single then "This light is not responding, so its status is unknown."
        else "These lights are not responding, so their status is unknown."
      modeTab = None
      display(note)
    else if !on then
      note.text = if single then "This light is switched off." else "These lights are switched off."
      modeTab = None
      display(note)
    else
      val held = lights.flatMap(light => debouncer.held(light.macAddress)).toSet
      if !held(Debouncer.Kind.Brightness) then
        agreed(enabled.map(_.brightness)).fold(brightness.clear())(brightness.show(_))
      if !held(Debouncer.Kind.Mode) then
        val selection = agreed(enabled.map(selectionOf))
        select(selection)
        val tab = selection.map:
          case Selection.White(_) => whiteTab
          case Selection.Custom(_) => colorTab
          case Selection.Chosen(_: Scene.Static) => staticTab
          case Selection.Chosen(_: Scene.Dynamic) => dynamicTab
        tab.foreach(chosen => if switched || !modeTab.contains(chosen) then modeTabs.select(chosen))
        modeTab = tab
      if !held(Debouncer.Kind.Speed) then
        val speeds = enabled.map:
          case dynamic: Status.Defined.Dynamic => Some(dynamic.speed)
          case _ => None
        if speeds.forall(_.isDefined) then agreed(speeds).flatten.fold(speed.clear())(speed.show(_))
      display(brightnessRow, modes)

  /**
   * Updates the signal bars to show a signal strength.
   *
   * @param strength The signal strength, if known.
   */
  private def showSignal(strength: Option[Signal]): Unit =
    val lit = strength.fold(0):
      case Signal.Good => 3
      case Signal.Fair => 2
      case Signal.Poor => 1
    val style = strength.fold("signal-off")(known => s"signal-${known.toString.toLowerCase}")
    signalBars.zipWithIndex.foreach: (bar, index) =>
      Theme.restyle(bar, "signal-bar", if index < lit then style else "signal-off")

  /**
   * Shows only the specified nodes of the status.
   *
   * @param shown The nodes to show.
   */
  private def display(shown: Node*): Unit =
    statusNodes.foreach(node => node.visible = shown.contains(node))

/**
 * Definitions associated with light cards.
 */
object LightCard:

  /** The stylesheet that styles light cards. */
  private val Stylesheet = getClass.getResource("LightCard.css").toExternalForm

  /** The pattern that finds the path data in an icon's SVG file. */
  private val IconPath = """\sd="([^"]+)"""".r

  /**
   * The static scenes that have buttons, in the groups they are shown in, each with its heading and each in
   * alphabetical order. Rhythm is left out: it follows the time of day rather than showing a scene of its own.
   */
  private val StaticGroups: Seq[(String, Seq[Scene.Static])] =
    import Scene.Static.*
    Seq(
      "White" -> Seq(White, WarmWhite, Daylight, CoolWhite),
      "Functional" -> Seq(NightLight, Cozy, TrueColors, Relax, Focus, TVTime, PlantGrowth)
    ).map((heading, scenes) => heading -> alphabetical(scenes))

  /** The space between the heading of a group of scenes and its buttons, less than the gutter between groups. */
  private val GroupSpacing = Theme.Spacing / 2

  /** The color of a light that is reachable but switched off. */
  private val OffColor = Paint.rgb(58, 62, 70)

  /** How long the user must pause before a held-back change is sent. */
  private val QuietTime = java.time.Duration.ofMillis(150)

  /** The longest a change is held back while the user keeps changing it. */
  private val LongestWait = java.time.Duration.ofMillis(400)

  /**
   * The dynamic scenes that have buttons, in alphabetical order. The user scenes are left out: their colors and
   * effects are whatever the user set up in the WiZ app, so a button couldn't show what they look like.
   */
  private val ShownDynamic: Seq[Scene.Dynamic] =
    import Scene.Dynamic.*
    val users = Set(User1, User2, User3, User4, User5, User6, User7, User8, User9, User10)
    alphabetical(values.toSeq.filterNot(users))

  /**
   * Sorts scenes by name, ignoring case.
   *
   * @tparam S The type of scene.
   * @param scenes The scenes to sort.
   * @return The scenes in alphabetical order.
   */
  private def alphabetical[S <: Scene](scenes: Seq[S]): Seq[S] =
    scenes.sortBy(_.name.toLowerCase)

  /** The width and height of the square tile of a scene button. */
  private val TileSize = Theme.scaled(104)

  /** The space between the edge of a scene button and its contents, at the top and bottom. */
  private val TileInsetY = Theme.scaled(10)

  /** The space between the edge of a scene button and its contents, at the left and right. */
  private val TileInsetX = Theme.scaled(6)

  /** The width and height of a scene icon. */
  private val IconSize = Theme.scaled(48)

  /**
   * The width and height of the view box the icons' paths are drawn in. Each path is scaled from this square to
   * [[IconSize]], rather than to its own bounds, so it keeps its proportions and its place in the square.
   */
  private val IconViewBox = 24.0

  /** The width and height of the emblem in the header: the space around the swatch, and the size of a scene icon. */
  private val EmblemSize = Theme.scaled(72)

  /** The least space between a scene icon and the name below it. */
  private val IconGap = Theme.scaled(10)

  /**
   * A slider the user drags to choose a value within a range, in steps, followed by a caption.
   *
   * While the user drags it, the thumb snaps to the steps, the caption follows it and each new value is passed to
   * `onChange`, and `onSettle` is called when they let go. Values shown with [[show]] move the slider without calling
   * either, and are ignored while the user is dragging, so the light's reported state can't pull the slider out from
   * under them. Disabling the level dims it and stops the user from dragging it.
   *
   * @param minimum  The smallest value.
   * @param maximum  The largest value.
   * @param units    The unit of the value.
   * @param step     The difference between neighboring values the user can choose.
   * @param variant  The style class that colors the track.
   * @param onChange Called with each value the user chooses.
   * @param onSettle Called when the user lets go of the slider.
   */
  private final class Level(minimum: Int, maximum: Int, units: String, step: Int, variant: String)(
    onChange: Int => Unit,
    onSettle: () => Unit
  ) extends HBox:

    /** The slider that shows and chooses the value. */
    private val slider = new Slider(minimum, maximum, minimum):
      maxWidth = Double.MaxValue
      hgrow = Priority.Always
      majorTickUnit = step
      minorTickCount = 0
      snapToTicks = true
      blockIncrement = (maximum - minimum) / 20.0
      styleClass ++= Seq("color-slider", variant)

    /** The number that describes the value. */
    private val number = Theme.styled("field-value")

    /** The unit of the number. */
    private val unit = Theme.styled("meter-unit", units)

    /** The value last shown or chosen. */
    private var current = minimum

    /** Whether the slider is being moved by [[show]] rather than by the user. */
    private var showing = false

    spacing = Theme.Spacing
    padding = Insets(Theme.scaled(10), 0, Theme.scaled(10), 0)
    alignment = Pos.CenterLeft
    children = Seq(slider, caption(number, unit))
    slider.value.onChange: (_, _, value) =>
      val chosen = ((value.doubleValue - minimum) / step).round.toInt * step + minimum
      if !showing && chosen != current then
        current = chosen
        number.text = chosen.toString
        onChange(chosen)
    slider.valueChanging.onChange((_, _, changing) => if !changing then onSettle())
    clear()

    /**
     * Shows a value, unless the user is dragging the slider.
     *
     * @param value The value to show.
     */
    def show(value: Int): Unit =
      if !slider.valueChanging.value then
        showing = true
        try slider.value = value
        finally showing = false
        current = value
        number.text = value.toString
        unit.text = units

    /** Returns the value this level shows, or none if it shows a dash. */
    def value: Option[Int] =
      Option.when(current != Int.MinValue)(current)

    /** Shows that there is no value: the slider stays where it is, but the caption shows a dash. */
    def clear(): Unit =
      if !slider.valueChanging.value then
        current = Int.MinValue
        number.text = "—"
        unit.text = ""

  /**
   * Holds back the changes the user makes until they pause, so a burst of changes sends only its last one.
   *
   * Changes are kept per light and per [[Debouncer.Kind]] of update, so a new brightness replaces a pending brightness
   * but never a pending switch on or off. Temperatures, colors and scenes are all the same kind, the light's mode, so
   * only the last mode the user chose is sent. A pending change is sent once [[QuietTime]] has passed without another
   * of its kind, or when [[LongestWait]] has passed since the first one held back, so a long drag still sends now and
   * then and the light follows it. [[flush]] sends every pending change at once. It runs on the JavaFX thread, like the
   * card.
   *
   * @param send The function to send each change to.
   */
  private final class Debouncer(send: (MacAddress, Update) => Unit):

    /** The changes that haven't been sent yet, by light and kind of update. */
    private val pending = mutable.LinkedHashMap.empty[(MacAddress, Debouncer.Kind), Pending]

    /**
     * Returns the kinds of change that are being held back for a light.
     *
     * @param macAddress The MAC address of the light.
     * @return The kinds of change that haven't been sent to the light yet.
     */
    def held(macAddress: MacAddress): Set[Debouncer.Kind] =
      pending.keysIterator.collect { case (`macAddress`, kind) => kind }.toSet

    /**
     * Holds back a change, replacing any pending change of the same kind to the same light.
     *
     * @param macAddress The MAC address of the light to change.
     * @param update     The change to make.
     */
    def submit(macAddress: MacAddress, update: Update): Unit =
      val key = (macAddress, Debouncer.Kind.of(update))
      pending.get(key) match
        case Some(held) =>
          held.update = update
          if System.nanoTime - held.since >= LongestWait.toNanos then release(key) else held.timer.playFromStart()
        case None =>
          val timer = PauseTransition(FxDuration.millis(QuietTime.toMillis.toDouble))
          timer.setOnFinished(_ => release(key))
          pending(key) = Pending(update, System.nanoTime, timer)
          timer.play()

    /** Sends every pending change now, oldest first. */
    def flush(): Unit =
      pending.keys.toList.foreach(release)

    /**
     * Sends a pending change and stops its timer.
     *
     * @param key The light and kind of update of the change.
     */
    private def release(key: (MacAddress, Debouncer.Kind)): Unit =
      pending.remove(key).foreach: held =>
        held.timer.stop()
        send(key._1, held.update)

  /**
   * Definitions associated with debouncers.
   */
  private object Debouncer:

    /** A kind of change, of which at most one is held back per light. */
    enum Kind:

      /** Switching the light on or off. */
      case Power

      /** Setting the brightness. */
      case Brightness

      /** Setting the speed of a dynamic scene. */
      case Speed

      /** Setting the mode: white light, a custom color, a scene or a whole status. */
      case Mode

    /**
     * Definitions associated with kinds of change.
     */
    object Kind:

      /**
       * Returns the kind of an update.
       *
       * @param update The update.
       * @return The kind of the update.
       */
      def of(update: Update): Kind = update match
        case _: Update.Enabled => Power
        case _: Update.Brightness => Brightness
        case _: Update.Speed => Speed
        case _: (Update.Temperature | Update.Color | Update.Scene | Update.Dynamic | Update.Status) => Mode

  /**
   * The mode of a light that is on, as it is shown on the mode tabs.
   */
  private enum Selection:

    /**
     * White light.
     *
     * @param kelvin The temperature of the light.
     */
    case White(kelvin: Int)

    /**
     * A custom color.
     *
     * @param color The color of the light.
     */
    case Custom(color: Color)

    /**
     * A static or dynamic scene.
     *
     * @param scene The scene of the light.
     */
    case Chosen(scene: Scene)

  /**
   * A change that is being held back.
   *
   * @param update The latest change of its kind.
   * @param since  When the first change of its kind was held back, in nanoseconds.
   * @param timer  The timer that sends the change once the user pauses.
   */
  private final class Pending(var update: Update, val since: Long, val timer: PauseTransition)

  /**
   * Creates the caption that describes a value: its number followed by its unit.
   *
   * The unit is not bold, because the bold "%" of the system font is drawn cut off on the right.
   *
   * @param number The label of the number.
   * @param unit   The label of the unit.
   * @return The caption.
   */
  private def caption(number: Label, unit: Label): HBox =
    new HBox:
      spacing = Theme.scaled(2)
      prefWidth = Theme.scaled(64)
      minWidth = Region.UsePrefSize
      alignment = Pos.BaselineLeft
      children = Seq(number, unit)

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
      prefTileWidth = TileSize
      prefTileHeight = TileSize
      prefColumns = 5
      children = buttons

  /**
   * Returns the name of the Material Symbols Light icon that represents a scene.
   *
   * Every scene that has a button has its own icon. User scenes don't have buttons, so they share the plain bulb.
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
      case Scene.Dynamic.User1
        | Scene.Dynamic.User2
        | Scene.Dynamic.User3
        | Scene.Dynamic.User4
        | Scene.Dynamic.User5
        | Scene.Dynamic.User6
        | Scene.Dynamic.User7
        | Scene.Dynamic.User8
        | Scene.Dynamic.User9
        | Scene.Dynamic.User10 => "lightbulb-2"

  /**
   * Returns the colors a scene shows, as closely as they are known, in the order its icon shows them.
   *
   * WiZ doesn't publish the colors of its scenes, so these are approximations. White scenes use the color of their
   * color temperature, and dynamic scenes list the colors they cycle through. A user scene's colors are whatever the
   * user chose in the WiZ app, so it has none.
   *
   * @param scene The scene to describe.
   * @return The colors of the scene, or none if they aren't known.
   */
  private def sceneColors(scene: Scene): Seq[Paint] = scene match
    case static: Scene.Static => static match
      case Scene.Static.Cozy => hex("#ff9a3c", "#ffb766")
      case Scene.Static.WarmWhite => Seq(kelvin(2700))
      case Scene.Static.Daylight => Seq(kelvin(4200))
      case Scene.Static.CoolWhite => Seq(kelvin(6500))
      case Scene.Static.NightLight => hex("#b85a12")
      case Scene.Static.Focus => Seq(kelvin(5000))
      case Scene.Static.Relax => Seq(kelvin(2400))
      case Scene.Static.TrueColors => Seq(kelvin(4000))
      case Scene.Static.TVTime => hex("#9a6fd1", "#ffb36b")
      case Scene.Static.PlantGrowth => hex("#e040fb", "#ff4f9a")
      case Scene.Static.White => Seq(kelvin(4000))
      case Scene.Static.Rhythm => Seq(kelvin(2700), kelvin(6500), kelvin(2700))
    case dynamic: Scene.Dynamic => dynamic match
      case Scene.Dynamic.Ocean => hex("#0057b8", "#00a8cc", "#40e0d0")
      case Scene.Dynamic.Romance => hex("#ff2d6f", "#c2185b", "#ff8fb1")
      case Scene.Dynamic.Sunset => hex("#ff7a00", "#ff3d3d", "#c2387f")
      case Scene.Dynamic.Party => hex("#ff1744", "#ffea00", "#00e676", "#2979ff", "#d500f9")
      case Scene.Dynamic.Fireplace => hex("#ff3d00", "#ff7a00", "#ffb300")
      case Scene.Dynamic.Forest => hex("#1b7a2f", "#7cb342", "#c0ca33")
      case Scene.Dynamic.PastelColors => hex("#ffb3c6", "#b3d9ff", "#b9fbc0", "#fff3b0")
      case Scene.Dynamic.WakeUp => hex("#ff6a00") :+ kelvin(4500)
      case Scene.Dynamic.Bedtime => kelvin(3500) +: hex("#ff7a1a", "#a83200")
      case Scene.Dynamic.Spring => hex("#9be15d", "#ffb7c5", "#fff59d")
      case Scene.Dynamic.Summer => hex("#ffd54f", "#ff9800", "#4fc3f7")
      case Scene.Dynamic.Fall => hex("#e65100", "#bf360c", "#ffb300")
      case Scene.Dynamic.DeepDive => hex("#0d47a1", "#283593", "#00838f")
      case Scene.Dynamic.Jungle => hex("#1b5e20", "#43a047", "#00897b", "#c6ff00")
      case Scene.Dynamic.Mojito => hex("#76ff03", "#1de9b6", "#e8ffe0")
      case Scene.Dynamic.Club => hex("#ff00cc", "#7b00ff", "#00c3ff")
      case Scene.Dynamic.Christmas => hex("#e53935", "#2e7d32", "#fff4e0")
      case Scene.Dynamic.Halloween => hex("#ff6d00", "#7b1fa2", "#ff9100")
      case Scene.Dynamic.Candlelight => hex("#ff8a1f", "#ffb054", "#ff7a00")
      case Scene.Dynamic.GoldenWhite => hex("#ffbf5e", "#ffe0a3")
      case Scene.Dynamic.Pulse => kelvin(4000) +: hex("#8a7a66")
      case Scene.Dynamic.Steampunk => hex("#b87333", "#ff8f00", "#8d6e63")
      case Scene.Dynamic.Diwali => hex("#ff9800", "#ffeb3b", "#e91e63", "#ff5722")
      case Scene.Dynamic.Alarm => hex("#ff1a1a", "#8b0000")
      case Scene.Dynamic.SnowySky => hex("#e3f2fd", "#90caf9", "#ffffff")
      case Scene.Dynamic.User1
        | Scene.Dynamic.User2
        | Scene.Dynamic.User3
        | Scene.Dynamic.User4
        | Scene.Dynamic.User5
        | Scene.Dynamic.User6
        | Scene.Dynamic.User7
        | Scene.Dynamic.User8
        | Scene.Dynamic.User9
        | Scene.Dynamic.User10 => Seq.empty

  /**
   * Parses CSS hex colors.
   *
   * @param colors The hex colors to parse.
   * @return The colors.
   */
  private def hex(colors: String*): Seq[Paint] =
    colors.map(Paint.web)

  /**
   * Returns the CSS fill of a scene icon: its color, or a diagonal gradient of its colors.
   *
   * @param colors The colors of the scene, which must not be empty.
   * @return The CSS fill of the icon.
   */
  private def iconFill(colors: Seq[Paint]): String =
    if colors.size == 1 then Theme.css(colors.head)
    else colors.map(Theme.css).mkString("linear-gradient(to bottom right, ", ", ", ")")

  /**
   * Reads the path of the icon that represents a scene from its SVG file in the `icons' folder.
   *
   * @param scene The scene to represent.
   * @return The path data of the icon.
   */
  private def iconPath(scene: Scene): String =
    val file = s"icons/material-symbols-light--${iconName(scene)}.svg"
    Using.resource(Source.fromURL(getClass.getResource(file), "UTF-8")): source =>
      IconPath.findFirstMatchIn(source.mkString).fold("")(_.group(1))

  /**
   * Creates the icon that represents a scene, filled with the scene's colors, or the plain icon color if they aren't
   * known.
   *
   * @param scene The scene to represent.
   * @param size  The width and height of the icon.
   * @return The icon.
   */
  private def sceneIcon(scene: Scene, size: Double): Pane =
    val path = iconPath(scene)
    val colors = sceneColors(scene)
    new Pane:
      minWidth = size
      maxWidth = size
      minHeight = size
      maxHeight = size
      cache = true
      children = new SVGPath:
        content = path
        transforms = Seq(new Scale(size / IconViewBox, size / IconViewBox, 0, 0))
        if colors.nonEmpty then style = s"-fx-fill: ${iconFill(colors)};"
        styleClass += "scene-icon"

  /**
   * Creates a button that shows a scene: its icon, filled with the scene's colors, above its name. The view decides
   * what pressing it does.
   *
   * The contents fill the button's square. The icon is kept at least [[IconGap]] above the name, and the space left
   * over is shared above the icon, between the icon and the name, and below the name, so names of one or two lines
   * both sit well.
   *
   * @param scene The scene to show.
   * @return The button.
   */
  private def sceneButton(scene: Scene): Button =
    val icon = sceneIcon(scene, IconSize)
    val name = scene.name
    def space(least: Double = 0): Region =
      new Region:
        minHeight = least
        vgrow = Priority.Always
    new Button:
      contentDisplay = ContentDisplay.GraphicOnly
      maxWidth = Double.MaxValue
      maxHeight = Double.MaxValue
      styleClass = Seq("scene-button")
      graphic = new VBox:
        alignment = Pos.TopCenter
        padding = Insets(TileInsetY, TileInsetX, TileInsetY, TileInsetX)
        minWidth = TileSize
        maxWidth = TileSize
        minHeight = TileSize
        maxHeight = TileSize
        children = Seq(
          space(),
          icon,
          space(IconGap),
          new Label(name):
            wrapText = true
            textAlignment = TextAlignment.Center
            alignment = Pos.Center
            styleClass += "scene-name"
          ,
          space()
        )

  /**
   * Returns the value that every one of some values agrees on.
   *
   * @tparam A The type of value.
   * @param values The values.
   * @return The value they all share, or none if they differ or there are none.
   */
  private def agreed[A](values: Seq[A]): Option[A] =
    values.headOption.filter(first => values.forall(_ == first))

  /**
   * Returns the mode of a light that is on.
   *
   * @param status The status of the light.
   * @return The mode of the light.
   */
  private def selectionOf(status: Status.Enabled): Selection = status match
    case Status.White(kelvin, _) => Selection.White(kelvin)
    case Status.Custom(color, _) => Selection.Custom(color)
    case defined: Status.Defined => Selection.Chosen(defined.scene)

  /**
   * Returns the color a light that is on shines with.
   *
   * @param status The status of the light.
   * @return The color the light shines with.
   */
  private def shine(status: Status.Enabled): Paint = status match
    case Status.White(temperature, _) => kelvin(temperature)
    case Status.Custom(color, _) => Theme.blend(color.red, color.green, color.blue, color.cool, color.warm)
    case defined: Status.Defined => sceneColors(defined.scene).headOption.getOrElse(kelvin(Temperature.Medium))

  /**
   * Returns the fill of the swatch for some lights.
   *
   * The swatch is empty if no light's status is known, and dark if none is on. Lights that agree on a mode are drawn
   * the way that mode looks, with a gradient for a scene of several colors. Lights that don't agree are drawn as a
   * gradient of the colors they shine with.
   *
   * @param statuses The known statuses of the lights.
   * @param enabled  The statuses of the lights that are on.
   * @return The fill of the swatch.
   */
  private def fill(statuses: Seq[Status], enabled: Seq[Status.Enabled]): scalafx.scene.paint.Paint =
    if statuses.isEmpty then Paint.Transparent
    else if enabled.isEmpty then OffColor
    else agreed(enabled.map(selectionOf)) match
      case Some(Selection.Chosen(scene)) if sceneColors(scene).sizeIs > 1 => gradient(sceneColors(scene))
      case Some(_) => shine(enabled.head)
      case None =>
        val colors = enabled.map(shine).distinct
        if colors.sizeIs > 1 then gradient(colors) else colors.head

  /**
   * Returns a diagonal gradient through colors.
   *
   * @param colors The colors, of which there must be at least two.
   * @return The gradient.
   */
  private def gradient(colors: Seq[Paint]): LinearGradient =
    LinearGradient(0, 0, 1, 1, true, CycleMethod.NoCycle,
      colors.zipWithIndex.map((color, index) => Stop(index / (colors.size - 1.0), color)).toList)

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
