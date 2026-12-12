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

import javafx.application.ColorScheme
import javafx.collections.ListChangeListener
import javafx.scene.Scene
import javafx.scene.layout.Region
import javafx.stage.Window

/**
 * Whether the application is light or dark.
 *
 * @param label  The name of the choice, as it is shown in the View menu.
 * @param scheme The color scheme the application's windows use, or none to use the one the operating system prefers.
 */
private[ui] enum Appearance(val label: String, val scheme: Option[ColorScheme]):

  /** Light or dark, whichever the operating system prefers at the time. */
  case System extends Appearance("System", None)

  /** Always light. */
  case Light extends Appearance("Light", Some(ColorScheme.LIGHT))

  /** Always dark. */
  case Dark extends Appearance("Dark", Some(ColorScheme.DARK))

  /** The value this choice is stored in the settings as, or none for [[System]], which is the default. */
  def setting: Option[String] =
    scheme.map(_.name.toLowerCase)

/**
 * Definitions associated with appearances.
 */
private[ui] object Appearance:

  /** The key the appearance is stored in the settings under. */
  val Key = "appearance"

  /**
   * Returns the appearance a setting stands for.
   *
   * @param setting The value stored in the settings, if any.
   * @return The appearance, which is [[System]] if nothing, or nothing that is understood, is stored.
   */
  def from(setting: Option[String]): Appearance =
    values.find(_.setting == setting).getOrElse(System)

  /**
   * Keeps every window in the appearance the user prefers from now on: the windows that are open whenever the preference
   * changes, and each window as it opens. Dialogs, menus and tooltips are windows too, with scenes of their own.
   *
   * A window is only known to be opening once its native window exists, so one with a title bar must also be given to
   * [[prepare]] before it is shown, or it starts out blank and white, with the title bar the operating system prefers.
   *
   * @param preferences The preferences that hold the appearance.
   */
  def follow(preferences: Preferences): Unit =
    def show(): Unit =
      val scheme = preferences.appearance.scheme.orNull
      Window.getWindows.forEach(window => Option(window.getScene).foreach(_.getPreferences.setColorScheme(scheme)))
    val opened: ListChangeListener[Window] = _ => show()
    Window.getWindows.addListener(opened)
    preferences.onChanged(() => show())
    show()

  /**
   * Gets the scene of a window that is about to be shown ready, so the window looks right from the moment it appears.
   *
   * JavaFX gives a native window its title bar and background when it creates it, from the color scheme and the fill of
   * its scene, and shows it before it draws anything in it. The fill is white by default, so this makes it the background
   * of the scene's root, and keeps it so when the appearance changes.
   *
   * @param scene  The scene of the window, whose root must already be themed.
   * @param scheme The color scheme to start with, or none to use the one the operating system prefers.
   */
  def prepare(scene: Scene, scheme: Option[ColorScheme]): Unit =
    scene.getPreferences.setColorScheme(scheme.orNull)
    scene.getRoot match
      case root: Region =>
        def fill(): Unit =
          Option(root.getBackground).flatMap(_.getFills.asScala.lastOption).foreach(last => scene.setFill(last.getFill))
        root.backgroundProperty.addListener((_, _, _) => fill())
        root.applyCss()
        fill()
      case _ => ()

  /**
   * Returns the color scheme of a window, which the windows that belong to it start with.
   *
   * @param window The window, if any.
   * @return The color scheme of the window, if it has a scene.
   */
  def schemeOf(window: Option[Window]): Option[ColorScheme] =
    window.flatMap(shown => Option(shown.getScene)).map(_.getPreferences.getColorScheme)
