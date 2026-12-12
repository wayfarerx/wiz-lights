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

import scalafx.beans.property.{ReadOnlyObjectProperty, ReadOnlyObjectWrapper}
import scalafx.geometry.Pos
import scalafx.scene.control.{Button, Tooltip}
import scalafx.scene.layout.{BorderPane, HBox, Priority, StackPane, VBox}

import model.{Light, MacAddress}
import VirtualGroup.Member

/**
 * The side of the main window that lists the lights, in two tabs: Devices, which shows the rooms, groups and lights
 * on the network and is selected at first, and Groups, which shows the user's virtual groups.
 *
 * Below the Devices tree is a bar with a button that looks for lights on the network again, as at start-up, and below
 * the Groups tree is a bar of buttons that create a virtual group, remove the selected members and virtual
 * groups, and edit the members of the virtual group the selection is in. A virtual group created from either tab is
 * revealed in the Groups tab and renamed.
 *
 * The selection properties follow the tree in the selected tab, as described by [[LightingView]]. Names and virtual
 * groups are shared by both tabs, and every change to them is passed to `onChange` so it can be saved. So is the
 * appearance the user chooses, which every window of the application follows from when the sidebar is created.
 *
 * This view is not thread-safe: like any other node, it must only be used on the JavaFX application thread.
 *
 * @param settings  The names, virtual groups, light locations and appearance to start with, by key.
 * @param onChange  Called with the key of each setting that changes and its new value, or none if it was removed.
 * @param onRefresh Called when the user asks to look for lights on the network again.
 */
final class Sidebar(
  settings: Map[String, String],
  onChange: (String, Option[String]) => Unit,
  onRefresh: () => Unit
) extends VBox:

  /** The names and virtual groups shared by the tabs, and the appearance of the application. */
  private[ui] val preferences = Preferences(settings, onChange)

  /** The tab that shows the rooms, groups and lights on the network. */
  private[ui] val devicesTab = TabBar.Tab("Devices")

  /** The tab that shows the virtual groups. */
  private[ui] val groupsTab = TabBar.Tab("Groups")

  /** The bar that selects a tab. */
  private val tabs = TabBar(devicesTab, groupsTab)

  /** The tree of rooms, groups and lights. */
  private[ui] val devices = DevicesView(preferences, reveal)

  /** The tree of virtual groups. */
  private[ui] val groups = GroupsView(preferences, reveal)

  /** The writable side of [[selectedLight]]. */
  private val selected = ReadOnlyObjectWrapper[Option[Light]](this, "selectedLight", None)

  /** The light whose item is the only one selected in the selected tab, as described by [[LightingView]]. */
  val selectedLight: ReadOnlyObjectProperty[Option[Light]] = selected.readOnlyProperty

  /** The writable side of [[selectedName]]. */
  private val selectedNaming = ReadOnlyObjectWrapper[Option[String]](this, "selectedName", None)

  /** The name of the only light selected in the selected tab, as described by [[LightingView]]. */
  val selectedName: ReadOnlyObjectProperty[Option[String]] = selectedNaming.readOnlyProperty

  /** The writable side of [[selectedLights]]. */
  private val selectedMembers = ReadOnlyObjectWrapper[Seq[Light]](this, "selectedLights", Seq.empty[Light])

  /** Every light in the items selected in the selected tab, as described by [[LightingView]]. */
  val selectedLights: ReadOnlyObjectProperty[Seq[Light]] = selectedMembers.readOnlyProperty

  /** The writable side of [[selectedGroupName]]. */
  private val selectedGroupLabel = ReadOnlyObjectWrapper[Option[String]](this, "selectedGroupName", None)

  /** The label of the items selected in the selected tab, as described by [[LightingView]]. */
  val selectedGroupName: ReadOnlyObjectProperty[Option[String]] = selectedGroupLabel.readOnlyProperty

  /** The prompt shown in the Groups tab while there are no virtual groups. */
  private val placeholder = Theme.placeholder(
    "No groups",
    "Click + to create a group, or right-click rooms, groups or lights in Devices to add them to one."
  )

  /** The Groups tab: the tree, with its prompt over it, above a bar of buttons. */
  private val groupsPane = new BorderPane:
    center = new StackPane:
      children = Seq(groups, placeholder)
    bottom = new HBox:
      styleClass += "tool-row"
      children = Seq(
        new Button("+"):
          tooltip = Tooltip("New group")
          onAction = _ => groups.createEmptyGroup()
        ,
        new Button("−"):
          tooltip = Tooltip("Remove the selected members and delete the selected groups")
          disable <== !groups.canRemove
          onAction = _ => groups.removeSelected()
        ,
        new Button("Members…"):
          tooltip = Tooltip("Choose the rooms, groups and lights in the selected group")
          disable <== !groups.canEditMembers
          onAction = _ => groups.editMembers()
      )

  /** The Devices tab: the tree above a bar with a refresh button. */
  private val devicesPane = new BorderPane:
    center = devices
    bottom = new HBox:
      styleClass += "tool-row"
      children = Seq(
        new Button:
          graphic = Emblem.icon("refresh", Theme.scaled(18))
          tooltip = Tooltip("Look for lights on the network again")
          accessibleText = "Refresh"
          onAction = _ => onRefresh()
      )

  /** The bodies of the tabs, only one of which is shown. */
  private val body = new StackPane:
    children = Seq(TabBar.body(devicesTab, devicesPane), TabBar.body(groupsTab, groupsPane))

  Appearance.follow(preferences)
  placeholder.alignment = Pos.TopCenter
  placeholder.mouseTransparent = true
  placeholder.visible <== !groups.hasGroups
  VBox.setVgrow(body, Priority.Always)
  styleClass ++= Seq(Theme.StyleClass, "sidebar")
  stylesheets ++= Seq(Theme.Stylesheet, Sidebar.Stylesheet)
  children = Seq(tabs, body)
  devicesTab.selected.onChange((_, _, on) => if on then follow(devices))
  groupsTab.selected.onChange((_, _, on) => if on then follow(groups))
  follow(devices)

  /**
   * Gets the scene of the main window ready to be shown in the appearance the user prefers, as [[Appearance]] describes.
   *
   * @param scene The scene of the main window, whose root must already be themed.
   */
  def prepare(scene: javafx.scene.Scene): Unit =
    Appearance.prepare(scene, preferences.appearance.scheme)

  /**
   * Updates the lights in both tabs, and remembers where they are.
   *
   * @param lights The latest versions of the lights that changed.
   */
  def update(lights: Iterable[Light]): Unit =
    devices.update(lights)
    groups.update(lights)
    preferences.remember(lights)

  /** Returns the tree in the selected tab. */
  private[ui] def active: LightingView =
    if groupsTab.selected.value then groups else devices

  /**
   * Selects a tab.
   *
   * @param tab The tab to select.
   */
  private[ui] def show(tab: TabBar.Tab): Unit =
    tabs.select(tab)

  /** Returns the lights selected in the selected tab: the only one selected, or every light in the selected items. */
  private[ui] def targets: Seq[Light] =
    (selectedLight.value.toSeq ++ selectedLights.value).distinctBy(_.macAddress)

  /** True if anything is selected in the selected tab, even if it holds no lights. */
  private[ui] def hasSelection: Boolean =
    active.selectedNodes.nonEmpty

  /**
   * Captures the state of the lights selected in the selected tab, or of every light if nothing is selected there, with
   * the names the user gave them. Lights whose status isn't known are left out.
   *
   * @return The snapshot of the lights.
   */
  private[ui] def snapshot: Snapshot =
    val captured = if hasSelection then targets else devices.lights.values
    Snapshot.of(captured, macAddress => preferences.name(Member.LightMember(macAddress).key))

  /** Returns every light that has been seen or the settings describe, by MAC address. */
  private[ui] def lights: Map[MacAddress, Light] =
    devices.lights

  /** Looks for lights on the network again, as at start-up. */
  private[ui] def refresh(): Unit =
    onRefresh()

  /**
   * Makes the selection properties follow a tree.
   *
   * @param view The tree to follow.
   */
  private def follow(view: LightingView): Unit =
    selected.unbind()
    selected <== view.selectedLight
    selectedNaming.unbind()
    selectedNaming <== view.selectedName
    selectedMembers.unbind()
    selectedMembers <== view.selectedLights
    selectedGroupLabel.unbind()
    selectedGroupLabel <== view.selectedGroupName

  /**
   * Shows a virtual group in the Groups tab and starts renaming it.
   *
   * @param id The ID of the virtual group.
   */
  private def reveal(id: Int): Unit =
    tabs.select(groupsTab)
    groups.edit(VirtualGroup.nameKey(id))

/**
 * Definitions associated with sidebars.
 */
object Sidebar:

  /** The stylesheet of the sidebar. */
  private val Stylesheet: String = getClass.getResource("Sidebar.css").toExternalForm
