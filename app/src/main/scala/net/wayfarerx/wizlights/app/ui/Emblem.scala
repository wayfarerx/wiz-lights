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

import javax.xml.XMLConstants
import javax.xml.parsers.DocumentBuilderFactory

import scala.collection.concurrent.TrieMap
import scala.io.Source
import scala.util.Using

import javafx.scene.Group
import javafx.scene.shape as jfxs
import javafx.scene.shape.FillRule
import javafx.scene.transform as jfxt
import org.w3c.dom.Element

import scalafx.scene.effect.DropShadow
import scalafx.scene.layout.{Pane, StackPane}
import scalafx.scene.paint.{Color as Paint, CycleMethod, LinearGradient, Stop}
import scalafx.scene.shape.{Circle, SVGPath}
import scalafx.scene.transform.Scale

import model.{Color, Light, Scene, Status, Temperature}

/**
 * Shows what one or more lights look like, at any size: a swatch of their colors, glowing while any of them is on, or,
 * while every light that is on shows the same scene, that scene's icon.
 *
 * The swatch is drawn with [[showSwatch]] and the scene with [[showScene]], so a view can decide which scene to show,
 * such as one the user has just chosen. [[show]] does both from the lights alone. The emblem is themed, so
 * it is styled the same wherever it is placed.
 *
 * @param size The width and height of the emblem, which is also the size of a scene icon.
 */
final class Emblem(size: Double) extends StackPane:

  import Emblem.*

  /** The glow around the swatch of lights that are on. */
  private val glow = new DropShadow:
    radius = size * GlowRatio
    spread = 0.25

  /** The swatch that shows roughly what the lights look like. */
  private val swatch = new Circle:
    radius = size * SwatchRatio

  /**
   * The inline style of the swatch of lights that are all off: a dotted outline whose dots and gaps grow with the
   * emblem and fit evenly around it. It is inline because it is sized in code, and inline styles override the theme.
   */
  private val offStyle =
    val radius = size * SwatchRatio
    val width = math.max(OffMinWidth, size * OffWidthRatio)
    val dots = math.max(OffMinDots, (2 * math.Pi * radius / (width * OffSpacing)).round.toInt)
    val gap = 2 * math.Pi * radius / dots
    s"-fx-stroke: -wl-text; -fx-stroke-width: $width; -fx-stroke-dash-array: 0.01 ${gap - 0.01}; " +
      "-fx-stroke-line-cap: round;"

  /** The cross in the middle of the swatch, which is only shown while none of the lights is reachable. */
  private val cross =
    val arm = size * CrossRatio
    new SVGPath:
      content = s"M${-arm} ${-arm}L$arm ${arm}M${-arm} ${arm}L$arm ${-arm}"
      strokeWidth = math.max(CrossMinWidth, size * CrossWidthRatio)
      styleClass += "swatch-cross"
      visible = false

  /** The scene whose icon is shown in place of the swatch, if any. */
  private var shownScene: Option[Scene] = None

  minWidth = size
  minHeight = size
  styleClass += Theme.StyleClass
  stylesheets += Theme.Stylesheet
  children = Seq(swatch, cross)

  /**
   * Shows some lights: the swatch, and the scene every light that is on agrees on, if any.
   *
   * @param lights The lights to show.
   */
  def show(lights: Seq[Light]): Unit =
    showSwatch(lights)
    val enabled = lights.flatMap(_.status).collect { case on: Status.Enabled => on }
    showScene(agreed(enabled.map(selectionOf)).collect { case Selection.Chosen(chosen) => chosen })

  /**
   * Updates the swatch to show some lights. It is a dashed outline with a cross in the middle if no light's status is
   * known, the same outline without the cross if there are no lights, an empty dotted outline if no light is on, and
   * otherwise drawn as [[fill]] describes, glowing with the color of the first light that is on.
   *
   * @param lights The lights to show.
   */
  def showSwatch(lights: Seq[Light]): Unit =
    val statuses = lights.flatMap(_.status)
    val enabled = statuses.collect { case on: Status.Enabled => on }
    val paint = fill(enabled)
    if swatch.fill.value != paint.delegate then swatch.fill = paint
    val color = enabled.headOption.fold(Paint.Transparent)(shine)
    if glow.color.value != color.delegate then glow.color = color
    swatch.effect.value = if enabled.nonEmpty then glow.delegate else null
    val style = if statuses.nonEmpty && enabled.isEmpty then offStyle else ""
    if swatch.style.value != style then swatch.style = style
    Theme.restyle(swatch, "swatch" +: Option.when(statuses.isEmpty)("swatch-unknown").toSeq*)
    cross.visible = lights.nonEmpty && statuses.isEmpty

  /**
   * Shows the icon of a scene in place of the swatch, or shows the swatch if there is no scene. The icon is only rebuilt
   * when the scene changes.
   *
   * @param chosen The scene to show, or none to show the swatch.
   */
  def showScene(chosen: Option[Scene]): Unit =
    if chosen != shownScene then
      shownScene = chosen
      children = chosen.fold(Seq(swatch, cross))(shown => Seq(sceneIcon(shown, size)))

/**
 * Definitions associated with emblems.
 */
object Emblem:

  /** The radius of the swatch, as a fraction of the size of the emblem. */
  private val SwatchRatio = 30.0 / 72

  /** The radius of the swatch's glow, as a fraction of the size of the emblem. */
  private val GlowRatio = 28.0 / 72

  /** The width of the dotted outline of lights that are off, as a fraction of the size of the emblem. */
  private val OffWidthRatio = 3.0 / 72

  /** The narrowest the dotted outline of lights that are off may be, so it stays visible in small emblems. */
  private val OffMinWidth = 2.0

  /** The distance between the centers of the dots of lights that are off, as a multiple of the outline's width. */
  private val OffSpacing = 2.5

  /** The fewest dots the outline of lights that are off may have, so it still reads as a circle. */
  private val OffMinDots = 10

  /** How far the cross of unreachable lights reaches from its center, each way, as a fraction of the emblem's size. */
  private val CrossRatio = 10.0 / 72

  /** The width of the strokes of the cross of unreachable lights, as a fraction of the size of the emblem. */
  private val CrossWidthRatio = 4.0 / 72

  /** The narrowest the strokes of the cross may be, so it stays visible in small emblems. */
  private val CrossMinWidth = 1.5

  /** The emoji icons that have been read, by name, so each file is only read once. */
  private val Emojis = TrieMap.empty[String, EmojiIcon]

  /** The size of an emoji on a halo, as a fraction of the size of the halo. */
  private val HaloEmojiRatio = 0.7

  /** The brightness below which a color is hard to see on a dark background. */
  private val DarkBrightness = 0.3

  /** The color of the halo of a scene whose colors aren't known: the accent color. */
  private val HaloDefault = Paint.web("#4f6bed")

  /** The pattern that finds the path data in an icon's SVG file. */
  private val IconPath = """\sd="([^"]+)"""".r

  /**
   * The width and height of the view box the icons' paths are drawn in. Each path is scaled from this square to the
   * size of its icon, rather than to its own bounds, so it keeps its proportions and its place in the square.
   */
  private val IconViewBox = 24.0

  /**
   * The mode of a light that is on, as it is shown on the mode tabs.
   */
  private[ui] enum Selection:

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
   * Returns the name of the Fluent Emoji Flat icon that represents a scene.
   *
   * Every scene that has a button has its own icon. User scenes don't have buttons, so they share the sparkles.
   *
   * @param scene The scene to represent.
   * @return The name of the icon, as used in its file name.
   */
  private def iconName(scene: Scene): String = scene match
    case static: Scene.Static => static match
      case Scene.Static.Cozy => "couch-and-lamp"
      case Scene.Static.WarmWhite => "light-bulb"
      case Scene.Static.Daylight => "sun"
      case Scene.Static.CoolWhite => "ice"
      case Scene.Static.NightLight => "crescent-moon"
      case Scene.Static.Focus => "bullseye"
      case Scene.Static.Relax => "person-in-lotus-position"
      case Scene.Static.TrueColors => "artist-palette"
      case Scene.Static.TVTime => "television"
      case Scene.Static.PlantGrowth => "seedling"
      case Scene.Static.White => "bright-button"
      case Scene.Static.Rhythm => "musical-notes"
    case dynamic: Scene.Dynamic => dynamic match
      case Scene.Dynamic.Ocean => "water-wave"
      case Scene.Dynamic.Romance => "rose"
      case Scene.Dynamic.Sunset => "sunset"
      case Scene.Dynamic.Party => "party-popper"
      case Scene.Dynamic.Fireplace => "fire"
      case Scene.Dynamic.Forest => "evergreen-tree"
      case Scene.Dynamic.PastelColors => "rainbow"
      case Scene.Dynamic.WakeUp => "sunrise"
      case Scene.Dynamic.Bedtime => "bed"
      case Scene.Dynamic.Spring => "cherry-blossom"
      case Scene.Dynamic.Summer => "beach-with-umbrella"
      case Scene.Dynamic.Fall => "fallen-leaf"
      case Scene.Dynamic.DeepDive => "diving-mask"
      case Scene.Dynamic.Jungle => "parrot"
      case Scene.Dynamic.Mojito => "tropical-drink"
      case Scene.Dynamic.Club => "mirror-ball"
      case Scene.Dynamic.Christmas => "christmas-tree"
      case Scene.Dynamic.Halloween => "jack-o-lantern"
      case Scene.Dynamic.Candlelight => "candle"
      case Scene.Dynamic.GoldenWhite => "glowing-star"
      case Scene.Dynamic.Pulse => "beating-heart"
      case Scene.Dynamic.Steampunk => "gear"
      case Scene.Dynamic.Diwali => "diya-lamp"
      case Scene.Dynamic.Alarm => "police-car-light"
      case Scene.Dynamic.SnowySky => "cloud-with-snow"
      case Scene.Dynamic.User1
        | Scene.Dynamic.User2
        | Scene.Dynamic.User3
        | Scene.Dynamic.User4
        | Scene.Dynamic.User5
        | Scene.Dynamic.User6
        | Scene.Dynamic.User7
        | Scene.Dynamic.User8
        | Scene.Dynamic.User9
        | Scene.Dynamic.User10 => "sparkles"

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
   * Reads the path of a Material Symbols Light icon from its SVG file in the `icons` folder.
   *
   * @param name The name of the icon, such as `wb-sunny`.
   * @return The path data of the icon.
   */
  private def iconPath(name: String): String =
    val file = s"icons/material-symbols-light--$name.svg"
    Using.resource(Source.fromURL(getClass.getResource(file), "UTF-8")): source =>
      IconPath.findFirstMatchIn(source.mkString).fold("")(_.group(1))

  /**
   * Creates a Material Symbols Light icon, filled with the current text color of an `icon` style class.
   *
   * @param name The name of the icon, such as `refresh`.
   * @param size The width and height of the icon.
   * @return The icon.
   */
  private[ui] def icon(name: String, size: Double): Pane =
    new Pane:
      minWidth = size
      maxWidth = size
      minHeight = size
      maxHeight = size
      children = new SVGPath:
        content = iconPath(name)
        transforms = Seq(new Scale(size / IconViewBox, size / IconViewBox, 0, 0))
        styleClass += "icon"

  /**
   * Creates the icon that represents a scene: its full-color emoji, optionally on a halo of the scene's colors.
   *
   * The halo is a disc that fills the icon, painted with the scene's colors (or the accent color, if they aren't known)
   * and made translucent by the `scene-halo` style class, so the scene's colors show behind its emoji. The emoji is
   * then shrunk to sit inside the halo.
   *
   * @param scene The scene to represent.
   * @param size  The width and height of the icon.
   * @param halo  True to show the emoji on a halo of the scene's colors.
   * @return The icon.
   */
  private[ui] def sceneIcon(scene: Scene, size: Double, halo: Boolean = false): Pane =
    val emoji = emojiNode(iconName(scene), if halo then size * HaloEmojiRatio else size)
    emoji.getStyleClass.add("scene-icon")
    val pane = StackPane()
    pane.minWidth = size
    pane.maxWidth = size
    pane.minHeight = size
    pane.maxHeight = size
    pane.cache = true
    if halo then
      val colors = sceneColors(scene)
      val disc = jfxs.Circle(size / 2)
      disc.setFill(if colors.sizeIs > 1 then gradient(colors) else colors.headOption.getOrElse(HaloDefault))
      disc.getStyleClass.add("scene-halo")
      pane.delegate.getChildren.add(disc)
    pane.delegate.getChildren.add(emoji)
    pane

  /**
   * Creates the shapes of a Fluent Emoji Flat icon, scaled to a size.
   *
   * The shapes are scaled inside a group, so the group's bounds are the scaled bounds and layouts place it correctly.
   * If all of them are dark, they have the `scene-ink` style class, which fills them with a
   * color that shows on the background.
   *
   * @param name The name of the icon, as used in its file name.
   * @param size The width and height of the icon.
   * @return The icon's shapes.
   */
  private def emojiNode(name: String, size: Double): Group =
    val icon = Emojis.getOrElseUpdate(name, readEmoji(name))
    val shapes = icon.glyphs.map:
      case Glyph.Outline(data, fill, evenOdd) =>
        val path = jfxs.SVGPath()
        path.setContent(data)
        path.setFill(Paint.web(fill))
        if evenOdd then path.setFillRule(FillRule.EVEN_ODD)
        path
      case Glyph.Disc(x, y, radius, fill) =>
        val disc = jfxs.Circle(x, y, radius)
        disc.setFill(Paint.web(fill))
        disc
    if icon.dark then shapes.foreach(_.getStyleClass.add("scene-ink"))
    val scaled = Group(shapes*)
    scaled.getTransforms.add(jfxt.Scale(size / icon.viewBox, size / icon.viewBox, 0, 0))
    Group(scaled)

  /**
   * Reads a Fluent Emoji Flat icon from its SVG file in the `icons` folder.
   *
   * The files only use `path` and `circle` elements with solid fills, which may be set on an enclosing `g`, and
   * `fill-rule`. Any other element is ignored, and a shape whose fill is `none` is left out.
   *
   * @param name The name of the icon, as used in its file name.
   * @return The icon's view box and shapes, in drawing order.
   */
  private def readEmoji(name: String): EmojiIcon =
    val factory = DocumentBuilderFactory.newInstance()
    factory.setFeature(XMLConstants.FEATURE_SECURE_PROCESSING, true)
    factory.setAttribute(XMLConstants.ACCESS_EXTERNAL_DTD, "")
    factory.setAttribute(XMLConstants.ACCESS_EXTERNAL_SCHEMA, "")
    val document = Using.resource(getClass.getResourceAsStream(s"icons/fluent-emoji-flat--$name.svg")): stream =>
      factory.newDocumentBuilder().parse(stream)
    val root = document.getDocumentElement
    val viewBox = root.getAttribute("viewBox").trim.split("\\s+").lift(3).flatMap(_.toDoubleOption).getOrElse(32.0)
    def fillOf(element: Element): String =
      Iterator.iterate[org.w3c.dom.Node](element)(_.getParentNode)
        .takeWhile(_ != null)
        .collectFirst { case enclosing: Element if enclosing.hasAttribute("fill") => enclosing.getAttribute("fill") }
        .getOrElse("#000000")
    def number(element: Element, attribute: String): Double =
      element.getAttribute(attribute).toDoubleOption.getOrElse(0.0)
    val elements = root.getElementsByTagName("*")
    val glyphs = (0 until elements.getLength).map(elements.item).collect { case element: Element => element }.flatMap:
      element =>
        val fill = fillOf(element)
        element.getTagName match
          case "path" if fill != "none" =>
            Some(Glyph.Outline(element.getAttribute("d"), fill, element.getAttribute("fill-rule") == "evenodd"))
          case "circle" if fill != "none" =>
            Some(Glyph.Disc(number(element, "cx"), number(element, "cy"), number(element, "r"), fill))
          case _ => None
    EmojiIcon(viewBox, glyphs)

  /**
   * A shape in an emoji icon.
   */
  private enum Glyph:

    /** The shape's fill color. */
    def fill: String

    /**
     * A path.
     *
     * @param data    The path's SVG data.
     * @param fill    The path's fill color.
     * @param evenOdd True if the path is filled with the even-odd rule.
     */
    case Outline(data: String, fill: String, evenOdd: Boolean)

    /**
     * A circle.
     *
     * @param x      The x coordinate of the circle's center.
     * @param y      The y coordinate of the circle's center.
     * @param radius The circle's radius.
     * @param fill   The circle's fill color.
     */
    case Disc(x: Double, y: Double, radius: Double, fill: String)

  /**
   * An emoji icon, as read from its SVG file.
   *
   * @param viewBox The width and height of the square its shapes are drawn in.
   * @param glyphs  Its shapes, in drawing order.
   */
  private final case class EmojiIcon(viewBox: Double, glyphs: Seq[Glyph]):

    /** True if every shape is too dark to see on a dark background. */
    val dark: Boolean = glyphs.forall(glyph => Paint.web(glyph.fill).brightness < DarkBrightness)

  /**
   * Returns the value that every one of some values agrees on.
   *
   * @tparam A The type of value.
   * @param values The values.
   * @return The value they all share, or none if they differ or there are none.
   */
  private[ui] def agreed[A](values: Seq[A]): Option[A] =
    values.headOption.filter(first => values.forall(_ == first))

  /**
   * Returns the mode of a light that is on.
   *
   * @param status The status of the light.
   * @return The mode of the light.
   */
  private[ui] def selectionOf(status: Status.Enabled): Selection = status match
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
   * The swatch is empty if no light's status is known or none is on. Lights that agree on a mode are drawn
   * the way that mode looks, with a gradient for a scene of several colors. Lights that don't agree are drawn as a
   * gradient of the colors they shine with.
   *
   * @param enabled The statuses of the lights that are on.
   * @return The fill of the swatch.
   */
  private def fill(enabled: Seq[Status.Enabled]): scalafx.scene.paint.Paint =
    if enabled.isEmpty then Paint.Transparent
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
