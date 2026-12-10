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

import java.util.Properties

import scala.jdk.CollectionConverters.*
import scala.util.Using

import javafx.scene.control as jfxsc
import javafx.stage.Window

/**
 * The dialog that shows the application's name, version, description and copyright.
 *
 * They are read from `about.properties`, which the build generates from the same settings it packages the application
 * with. If it is missing, as when the application is run from an IDE that doesn't run the build's resource generators,
 * the name is used on its own.
 */
private[ui] object AboutDialog:

  /** The application's details, by key. */
  private val Details: Map[String, String] =
    Option(getClass.getResource("/net/wayfarerx/wizlights/app/about.properties")).fold(Map.empty): resource =>
      val properties = Properties()
      Using.resource(resource.openStream())(properties.load)
      properties.stringPropertyNames.asScala.map(key => key -> properties.getProperty(key)).toMap

  /** The name of the application. */
  val Name: String = Details.getOrElse("name", "WiZ Lights")

  /**
   * Shows the dialog and waits for the user to close it.
   *
   * @param owner The window the dialog belongs to, if any.
   */
  def show(owner: Option[Window]): Unit =
    val dialog = jfxsc.Dialog[jfxsc.ButtonType]()
    dialog.setTitle(s"About $Name")
    val version = Details.get("version").map(number => s"Version $number")
    dialog.setHeaderText((Name +: version.toSeq).mkString("\n"))
    dialog.setContentText(Seq("description", "copyright").flatMap(Details.get).mkString("\n\n"))
    dialog.getDialogPane.getButtonTypes.add(jfxsc.ButtonType.OK)
    owner.foreach(window => dialog.initOwner(window))
    dialog.showAndWait()
    ()
