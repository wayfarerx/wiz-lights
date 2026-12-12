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

import zio.Scope
import zio.test.*

/**
 * Tests for the light and dark palettes in `Theme.css`, which are read as text so the tests don't need JavaFX to run.
 */
object ThemeSpec extends ZIOSpecDefault:

  /** The contrast that WCAG asks of text. */
  private val TextContrast = 4.5

  /** The contrast that WCAG asks of large text and graphics, and which is enough for text that is meant to be faint. */
  private val GraphicContrast = 3.0

  /** The pattern that finds the declaration of a token. */
  private val Token = """(-wl-[a-z-]+):\s*([^;]+);""".r

  /** The pattern that finds a palette: a block of the `themed` style class that declares the background token. */
  private val Palette = """\.themed \{\s*(-wl-background:[^}]+)}""".r

  /** The pattern that finds a media rule, whose closing brace is the first that isn't indented. */
  private val Media = """(?s)@media [^{]*\{(.*?)\n}""".r

  /** The pattern that finds the selectors of a rule in a media rule. */
  private val Selectors = """([^{};]+)\{""".r

  /** The names of the stylesheets. */
  private val stylesheets: Seq[String] =
    Seq("Theme.css", "LightCard.css", "LightingView.css", "Sidebar.css", "DeviceView.css")

  /**
   * Reads a stylesheet without its comments.
   *
   * @param name The name of the stylesheet.
   * @return The text of the stylesheet without its comments.
   */
  private def read(name: String): String =
    Using.resource(Source.fromURL(getClass.getResource(name), "UTF-8"))(_.mkString)
      .replaceAll("""(?s)/\*.*?\*/""", "")

  /** The tokens of the light and dark palettes, in that order. */
  private val palettes: Seq[Map[String, String]] =
    Palette.findAllMatchIn(read("Theme.css")).map: palette =>
      Token.findAllMatchIn(palette.group(1)).map(token => token.group(1) -> token.group(2)).toMap
    .toSeq

  /** The pairs of foreground and background tokens that are shown together, with the contrast each needs. */
  private val pairs: Seq[(String, String, Double)] =
    val surfaces = Seq("-wl-background", "-wl-surface")
    surfaces.map(("-wl-text", _, TextContrast)) ++
      surfaces.map(("-wl-muted", _, GraphicContrast)) ++
      surfaces.map(("-wl-faint", _, GraphicContrast)) ++
      Seq(
        ("-wl-muted", "-wl-surface", TextContrast),
        ("-wl-text", "-wl-surface-hover", TextContrast),
        ("-wl-accent", "-wl-surface", TextContrast),
        ("-wl-accent", "-wl-surface-active", GraphicContrast),
        ("-wl-on-accent", "-wl-accent-fill", TextContrast),
        ("-wl-on-accent", "-wl-accent-fill-hover", TextContrast),
        ("-wl-danger", "-wl-danger-surface", TextContrast),
        ("-wl-tooltip-text", "-wl-tooltip", TextContrast),
        ("-wl-signal-good", "-wl-surface", GraphicContrast),
        ("-wl-signal-poor", "-wl-surface", GraphicContrast)
      )

  /**
   * Returns the relative luminance of a color, as WCAG defines it.
   *
   * @param hex The color as six hex digits after a `#`.
   * @return The relative luminance, from 0 to 1.
   */
  private def luminance(hex: String): Double =
    val channels = hex.drop(1).grouped(2).map(Integer.parseInt(_, 16) / 255.0).map: channel =>
      if channel <= 0.04045 then channel / 12.92 else math.pow((channel + 0.055) / 1.055, 2.4)
    channels.zip(Seq(0.2126, 0.7152, 0.0722)).map(_ * _).sum

  /**
   * Returns the contrast ratio of two colors, as WCAG defines it.
   *
   * @param first  One color.
   * @param second The other color.
   * @return The contrast ratio, from 1 to 21.
   */
  private def contrast(first: String, second: String): Double =
    val (a, b) = (luminance(first), luminance(second))
    (a.max(b) + 0.05) / (a.min(b) + 0.05)

  /**
   * Returns the pairs of tokens that don't contrast enough in a palette.
   *
   * @param palette The palette.
   * @return A description of each pair that falls short.
   */
  private def illegible(palette: Map[String, String]): Seq[String] =
    pairs.collect:
      case (text, surface, least) if contrast(palette(text), palette(surface)) < least =>
        f"$text on $surface is ${contrast(palette(text), palette(surface))}%.2f, not $least"

  override def spec: Spec[TestEnvironment & Scope, Any] = suite("ThemeSpec")(
    test("has a light and a dark palette with the same tokens"):
      assertTrue(palettes.size == 2, palettes.head.keySet == palettes.last.keySet)
    ,
    test("has a light palette that is light and a dark palette that is dark"):
      assertTrue(palettes.map(palette => luminance(palette("-wl-background")) > 0.5) == Seq(true, false))
    ,
    test("only selects single style classes in media rules, because JavaFX ignores the condition for other selectors"):
      val selectors = stylesheets.map(read).flatMap(Media.findAllMatchIn(_)).map(_.group(1))
        .flatMap(Selectors.findAllMatchIn(_)).flatMap(_.group(1).split(",")).map(_.trim)
      assertTrue(selectors.contains(".themed"), selectors.filterNot(_.matches("""\.[a-z-]+""")) == Seq.empty[String])
    ,
    test("is legible in the light palette"):
      assertTrue(illegible(palettes.head) == Seq.empty[String])
    ,
    test("is legible in the dark palette"):
      assertTrue(illegible(palettes.last) == Seq.empty[String])
  )
