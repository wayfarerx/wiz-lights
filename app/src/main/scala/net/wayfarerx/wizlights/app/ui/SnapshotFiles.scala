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

import java.io.File
import java.nio.file.Path

import javafx.scene.control as jfxsc
import javafx.stage.{FileChooser, Window}

import model.{MacAddress, Update}

/**
 * Saves the state of the lights to `.wiz-lights` files and applies the states in them, as described by [[Snapshot]].
 *
 * Saving writes every light whose status is known. Opening a file sends each saved status to its light if that light is
 * reachable now, and then lists the saved lights that couldn't be reached, which are left as they are. Failures to read
 * or write a file are shown in an alert. The folder of the last file opened or saved is offered first the next time.
 *
 * Files are small, so they are read and written on the JavaFX thread while the user waits, like the file dialogs.
 *
 * @param sidebar The sidebar whose lights are saved and updated.
 * @param changes Called on the JavaFX thread with each change to a light.
 */
private[ui] final class SnapshotFiles(sidebar: Sidebar, changes: (MacAddress, Update) => Unit):

  import SnapshotFiles.*

  /** The folder of the last file opened or saved, if any. */
  private var folder: Option[File] = None

  /**
   * Asks the user for a file to save the state of the lights to, and saves it there.
   *
   * @param owner The window the dialogs belong to, if any.
   */
  def save(owner: Option[Window]): Unit =
    val chooser = fileChooser("Save Lights")
    chooser.setInitialFileName(s"$DefaultName.${Snapshot.Extension}")
    Option(chooser.showSaveDialog(owner.orNull)).map(file => Snapshot.withExtension(file.toPath)).foreach: file =>
      remember(file)
      Snapshot.write(file, sidebar.snapshot).left.foreach: problem =>
        alert(owner, s"Unable to save ${quoted(file)}", problem)

  /**
   * Asks the user for a file to open, and applies the states of the lights in it.
   *
   * @param owner The window the dialogs belong to, if any.
   */
  def open(owner: Option[Window]): Unit =
    val chooser = fileChooser("Open Lights")
    Option(chooser.showOpenDialog(owner.orNull)).map(_.toPath).foreach: file =>
      remember(file)
      Snapshot.read(file) match
        case Left(problem) => alert(owner, s"Unable to open ${quoted(file)}", problem)
        case Right(snapshot) => apply(owner, snapshot)

  /**
   * Sends each saved status to its light if that light is reachable, and lists the saved lights that aren't.
   *
   * @param owner    The window the alert belongs to, if any.
   * @param snapshot The saved states of the lights.
   */
  private def apply(owner: Option[Window], snapshot: Snapshot): Unit =
    val lights = sidebar.lights
    val (reachable, unreachable) =
      snapshot.lights.partition(entry => lights.get(entry.macAddress).exists(_.status.isDefined))
    reachable.foreach(entry => changes(entry.macAddress, Update.Status(entry.status)))
    if unreachable.nonEmpty then
      val names = unreachable.map(entry => entry.name.getOrElse(Theme.display(entry.macAddress))).mkString(", ")
      val one = unreachable.sizeIs == 1
      val header = if one then "1 light couldn't be reached" else s"${unreachable.size} lights couldn't be reached"
      val content =
        if reachable.isEmpty then s"None of the lights in the file could be reached, so nothing was changed: $names."
        else s"$names ${if one then "was left as it is" else "were left as they are"}. The other lights were set " +
          "as they were saved."
      alert(owner, header, content, jfxsc.Alert.AlertType.WARNING)

  /**
   * Creates a file chooser for snapshot files, starting in the folder of the last file used, if any.
   *
   * @param title The title of the dialog.
   * @return The file chooser.
   */
  private def fileChooser(title: String): FileChooser =
    val chooser = FileChooser()
    chooser.setTitle(title)
    chooser.getExtensionFilters.add(FileChooser.ExtensionFilter("WiZ Lights Files", s"*.${Snapshot.Extension}"))
    folder.filter(_.isDirectory).foreach(directory => chooser.setInitialDirectory(directory))
    chooser

  /**
   * Remembers the folder of a file, so it is offered first the next time.
   *
   * @param file The file that was opened or saved.
   */
  private def remember(file: Path): Unit =
    folder = Option(file.getParent).map(_.toFile)

/**
 * Definitions associated with snapshot files.
 */
private object SnapshotFiles:

  /** The name offered for a new file, before its extension. */
  private val DefaultName = "Lights"

  /**
   * Returns the name of a file in quotation marks.
   *
   * @param file The file.
   * @return Its name in quotation marks.
   */
  private def quoted(file: Path): String =
    s"“${file.getFileName}”"

  /**
   * Shows an alert and waits for the user to close it.
   *
   * @param owner   The window the alert belongs to, if any.
   * @param header  What happened.
   * @param content Why it happened, or what it means.
   * @param kind    The kind of alert.
   */
  private def alert(
    owner: Option[Window],
    header: String,
    content: String,
    kind: jfxsc.Alert.AlertType = jfxsc.Alert.AlertType.ERROR
  ): Unit =
    val shown = jfxsc.Alert(kind)
    shown.setTitle("WiZ Lights")
    shown.setHeaderText(header)
    shown.setContentText(content)
    owner.foreach(window => shown.initOwner(window))
    shown.showAndWait()
    ()
