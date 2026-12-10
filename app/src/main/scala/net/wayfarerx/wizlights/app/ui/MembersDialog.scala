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
import scala.jdk.OptionConverters.*

import javafx.scene.control as jfxsc
import javafx.scene.control.cell.CheckBoxTreeCell
import javafx.stage.Window

import VirtualGroup.Member
import LightingView.{Entry, Kind, Placed}

/**
 * A dialog that lets the user choose the members of a virtual group from a checklist.
 *
 * The checklist shows every room, group and light that has been seen or the settings describe, laid out as on the
 * Devices tab, followed by any members that aren't among them. Each box is checked if that room, group or light is a
 * member, and checking a room or group makes it a member without checking the lights in it.
 */
private[ui] object MembersDialog:

  /**
   * Shows the dialog and waits for the user to close it.
   *
   * @param owner   The window the dialog belongs to, if any.
   * @param group   The virtual group whose members to choose.
   * @param lights  Every light that has been seen or the settings describe, with where it belongs.
   * @param labelOf Returns the label of a room, group or light.
   * @return The members the user chose, or none if the user cancelled.
   */
  def show(
    owner: Option[Window],
    group: VirtualGroup,
    lights: Iterable[Placed],
    labelOf: Kind => String
  ): Option[Seq[Member]] =
    val laidOut = LightingView.topology(lights)
    val shown = laidOut.flatMap(all).flatMap(_.kind match
      case Kind.Device(member) => Some(member)
      case Kind.Virtual(_) => None
    ).toSet
    val unseen = group.members.filterNot(shown).map(member => Entry(member.key, Kind.Device(member), None, Seq.empty))
    val checks = mutable.ArrayBuffer.empty[(Member, jfxsc.CheckBoxTreeItem[String])]

    def item(entry: Entry): jfxsc.CheckBoxTreeItem[String] =
      val check = jfxsc.CheckBoxTreeItem[String](labelOf(entry.kind))
      check.setIndependent(true)
      check.setExpanded(true)
      entry.kind match
        case Kind.Device(member) =>
          check.setSelected(group.members.contains(member))
          checks += member -> check
        case Kind.Virtual(_) => ()
      entry.children.foreach(child => check.getChildren.add(item(child)))
      check

    val root = jfxsc.TreeItem[String]("Members")
    LightingView.sort(laidOut, labelOf).foreach(entry => root.getChildren.add(item(entry)))
    LightingView.sort(unseen, labelOf).foreach(entry => root.getChildren.add(item(entry)))
    val tree = jfxsc.TreeView[String](root)
    tree.setShowRoot(false)
    tree.getStyleClass.addAll(Theme.StyleClass, LightingView.StyleClass)
    tree.getStylesheets.addAll(Theme.Stylesheet, LightingView.Stylesheet)
    tree.setCellFactory(CheckBoxTreeCell.forTreeView[String]())
    tree.setPrefSize(Theme.scaled(360), Theme.scaled(420))

    val dialog = jfxsc.Dialog[jfxsc.ButtonType]()
    dialog.setTitle(s"${group.name} — Members")
    dialog.setHeaderText(s"Choose the rooms, groups and lights in “${group.name}”.")
    dialog.setResizable(true)
    dialog.getDialogPane.getButtonTypes.addAll(jfxsc.ButtonType.OK, jfxsc.ButtonType.CANCEL)
    dialog.getDialogPane.setContent(tree)
    owner.foreach(window => dialog.initOwner(window))
    dialog.showAndWait().toScala
      .filter(_ == jfxsc.ButtonType.OK)
      .map(_ => checks.collect { case (member, check) if check.isSelected => member }.toSeq)

  /**
   * Returns an entry and every entry in it.
   *
   * @param entry The entry.
   * @return The entry followed by every entry in it.
   */
  private def all(entry: Entry): Seq[Entry] =
    entry +: entry.children.flatMap(all)
