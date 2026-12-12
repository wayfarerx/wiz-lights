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

import javafx.scene.control as jfxsc
import javafx.scene.input.KeyCombination
import javafx.stage.Stage

import model.{MacAddress, Update}

/**
 * The application's menu bar, which macOS shows at the top of the screen.
 *
 *  - **File**: New Group (⌘N), New Group from Selection (⌃⌘N, or Ctrl+Shift+N elsewhere), Load… (⌘O), Save… (⌘S) and Close Window (⌘W). Load
 *    and Save apply and save the state of the lights in `.wiz-lights` files, through [[SnapshotFiles]]. Save only
 *    saves the selection in the selected tab, if there is one, and is then labeled Save Selection…. Closing the window
 *    quits the application. macOS adds the application menu, with Hide and Quit (⌘Q).
 *  - **Edit**: Undo, Redo, Cut, Copy, Paste, Delete and Select All act on the text field being typed in, such as a name
 *    being edited. Otherwise, Delete removes the selection in the Groups tab and Select All selects every item in the
 *    selected tab. Deselect All (⇧⌘A) and Rename act on the selected tab.
 *  - **View**: the Devices (⌘1) and Groups (⌘2) tabs, Expand All and Collapse All in the selected tab, System, Light and
 *    Dark, which make the application look the way the operating system prefers, light or dark, and Refresh (⌘R), which
 *    looks for lights on the network again.
 *  - **Lights**: Turn On and Turn Off the selected lights, Show Device Details (⌘I) of the selected light, and Forget
 *    the selected unavailable lights.
 *  - **Group**: Add to Group, Edit Members…, Remove from Group and Delete Group…, as in the right-click menus.
 *  - **Window**: Minimize (⌘M) and Zoom.
 *  - **Help**: About WiZ Lights.
 *
 * Items are enabled and labeled to match the selection whenever it, the selected tab or the focus changes, and again
 * just before a menu opens. Text actions are enabled while a text field has the focus, and do nothing if they don't
 * apply when they are chosen with their shortcut.
 *
 * @param sidebar The sidebar whose trees the menus act on.
 * @param details The view of the selected light, which shows its device details.
 * @param changes Called on the JavaFX thread with each change the user makes to a light.
 */
private[app] final class AppMenuBar(
  sidebar: Sidebar,
  details: LightView,
  changes: (MacAddress, Update) => Unit
) extends jfxsc.MenuBar:

  import AppMenuBar.*

  /** File ▸ New Group. */
  private val newGroup = item("New Group", "Shortcut+N")(sidebar.groups.createEmptyGroup())

  /**
   * File ▸ New Group from Selection. Shortcut is Ctrl outside macOS, where Ctrl+Shortcut+N would be New Group's Ctrl+N,
   * so Shift is used there instead.
   */
  private val newGroupFromSelection = item(
    "New Group from Selection",
    if OperatingSystem.isMacOS then "Ctrl+Shortcut+N" else "Shift+Shortcut+N"
  )(sidebar.active.createGroupFromSelection())

  /** Saves and loads the state of the lights. */
  private val files = SnapshotFiles(sidebar, changes)

  /** File ▸ Load. */
  private val loadFile = item("Load…", "Shortcut+O")(files.load(stage))

  /** File ▸ Save, or Save Selection while anything is selected. */
  private val saveFile = item("Save…", "Shortcut+S")(files.save(stage))

  /** File ▸ Close Window. */
  private val closeWindow = item("Close Window", "Shortcut+W")(stage.foreach(_.close()))

  /** Edit ▸ Undo. */
  private val undo = item("Undo", "Shortcut+Z")(text.filter(_.isUndoable).foreach(_.undo()))

  /** Edit ▸ Redo. */
  private val redo = item("Redo", "Shift+Shortcut+Z")(text.filter(_.isRedoable).foreach(_.redo()))

  /** Edit ▸ Cut. */
  private val cut = item("Cut", "Shortcut+X")(text.filter(_.isEditable).foreach(_.cut()))

  /** Edit ▸ Copy. */
  private val copy = item("Copy", "Shortcut+C")(text.foreach(_.copy()))

  /** Edit ▸ Paste. */
  private val paste = item("Paste", "Shortcut+V")(text.filter(_.isEditable).foreach(_.paste()))

  /** Edit ▸ Delete. */
  private val delete = item("Delete"):
    text match
      case Some(field) =>
        if field.isEditable && field.getSelection.getLength > 0 then field.deleteText(field.getSelection)
      case None => if showingGroups then sidebar.groups.removeSelected()

  /** Edit ▸ Select All. */
  private val selectAll = item("Select All", "Shortcut+A")(text.fold(sidebar.active.selectAll())(_.selectAll()))

  /** Edit ▸ Deselect All. */
  private val deselectAll = item("Deselect All", "Shift+Shortcut+A")(sidebar.active.clearSelection())

  /** Edit ▸ Rename. */
  private val rename = item("Rename")(sidebar.active.renameSelected())

  /** The tabs in the View menu, only one of which is selected. */
  private val tabs = jfxsc.ToggleGroup()

  /** View ▸ Devices. */
  private val devicesTab = radio("Devices", "Shortcut+1")(sidebar.show(sidebar.devicesTab))

  /** View ▸ Groups. */
  private val groupsTab = radio("Groups", "Shortcut+2")(sidebar.show(sidebar.groupsTab))

  /** View ▸ Expand All. */
  private val expandAll = item("Expand All")(sidebar.active.expandAll(true))

  /** View ▸ Collapse All. */
  private val collapseAll = item("Collapse All")(sidebar.active.expandAll(false))

  /** The appearances in the View menu, only one of which is selected. */
  private val appearances = jfxsc.ToggleGroup()

  /** View ▸ System, Light and Dark, with the appearance each chooses. */
  private val appearanceItems = Appearance.values.toSeq.map: appearance =>
    appearance -> radio(appearance.label)(sidebar.preferences.setAppearance(appearance))

  /** View ▸ Refresh. */
  private val refresh = item("Refresh", "Shortcut+R")(sidebar.refresh())

  /** Lights ▸ Turn On. */
  private val turnOn = item("Turn On")(switch(true))

  /** Lights ▸ Turn Off. */
  private val turnOff = item("Turn Off")(switch(false))

  /** Lights ▸ Show Device Details. */
  private val deviceDetails = item("Show Device Details", "Shortcut+I"):
    if sidebar.selectedLight.value.isDefined then details.showDevice()

  /** Lights ▸ Forget Light. */
  private val forget = item(LightingView.forgetLabel(1))(sidebar.active.forgetSelected())

  /** Group ▸ Add to Group, whose items are made from the virtual groups. */
  private val addToGroup = jfxsc.Menu("Add to Group")

  /** Group ▸ Edit Members. */
  private val editMembers = item("Edit Members…")(if showingGroups then sidebar.groups.editMembers())

  /** Group ▸ Remove from Group. */
  private val removeFromGroup = item("Remove from Group")(if showingGroups then sidebar.groups.removeSelectedMembers())

  /** Group ▸ Delete Group. */
  private val deleteGroup = item(GroupsView.deleteLabel(1))(if showingGroups then sidebar.groups.deleteSelectedGroups())

  /** Window ▸ Minimize. */
  private val minimize = item("Minimize", "Shortcut+M")(stage.foreach(_.setIconified(true)))

  /** Window ▸ Zoom. */
  private val zoom = item("Zoom")(stage.foreach(window => window.setMaximized(!window.isMaximized)))

  /** Help ▸ About. */
  private val about = item(s"About ${AboutDialog.Name}")(AboutDialog.show(stage))

  addToGroup.setMnemonicParsing(false)
  devicesTab.setToggleGroup(tabs)
  groupsTab.setToggleGroup(tabs)
  appearanceItems.foreach((_, choice) => choice.setToggleGroup(appearances))
  setUseSystemMenuBar(true)
  getMenus.setAll(
    menu("File", newGroup, newGroupFromSelection, separator, loadFile, saveFile, separator, closeWindow),
    menu("Edit", undo, redo, separator, cut, copy, paste, delete, separator, selectAll, deselectAll, separator, rename),
    menu(
      "View",
      Seq(devicesTab, groupsTab, separator, expandAll, collapseAll, separator)
        ++ appearanceItems.map(_._2)
        ++ Seq(separator, refresh)*
    ),
    menu("Lights", turnOn, turnOff, separator, deviceDetails, separator, forget),
    menu("Group", addToGroup, editMembers, removeFromGroup, deleteGroup),
    menu("Window", minimize, zoom),
    menu("Help", about)
  )
  getMenus.forEach(menu => menu.setOnShowing(_ => update(precise = true)))
  sidebar.devices.onRefreshed(() => update(precise = false))
  sidebar.groups.onRefreshed(() => update(precise = false))
  sidebar.devicesTab.selected.onChange((_, _, _) => update(precise = false))
  sceneProperty.addListener: (_, previous, current) =>
    Option(previous).foreach(_.focusOwnerProperty.removeListener(focusListener))
    Option(current).foreach(_.focusOwnerProperty.addListener(focusListener))
  update(precise = false)

  /** Updates the items when the focus moves. */
  private lazy val focusListener: javafx.beans.value.ChangeListener[javafx.scene.Node] =
    (_, _, _) => update(precise = false)

  /**
   * Enables, labels and checks the items to match the selection, the selected tab and the focus.
   *
   * @param precise True to also match the state of the focused text field, such as its selection, which isn't
   *                watched. Otherwise, every text action is enabled while a text field has the focus.
   */
  private def update(precise: Boolean): Unit =
    val view = sidebar.active
    val field = text
    val typing = field.isDefined
    val selected = field.exists(_.getSelection.getLength > 0)
    val editable = field.exists(_.isEditable)
    undo.setDisable(!typing || precise && !field.exists(_.isUndoable))
    redo.setDisable(!typing || precise && !field.exists(_.isRedoable))
    cut.setDisable(!editable || precise && !selected)
    copy.setDisable(!typing || precise && !selected)
    paste.setDisable(!editable)
    val removable = showingGroups && sidebar.groups.canRemove.value
    delete.setDisable(if typing then !editable || precise && !selected else !removable)
    saveFile.setText(if sidebar.hasSelection then "Save Selection…" else "Save…")
    deselectAll.setDisable(typing || view.selectedNodes.isEmpty)
    rename.setDisable(typing || !view.canRename)
    newGroupFromSelection.setDisable(view.selectedDeviceMembers.isEmpty)
    devicesTab.setSelected(!showingGroups)
    groupsTab.setSelected(showingGroups)
    appearanceItems.foreach((appearance, choice) => choice.setSelected(appearance == sidebar.preferences.appearance))
    val reachable = sidebar.targets.exists(_.status.isDefined)
    turnOn.setDisable(!reachable)
    turnOff.setDisable(!reachable)
    deviceDetails.setDisable(sidebar.selectedLight.value.isEmpty)
    val forgettable = view.forgettable
    forget.setText(LightingView.forgetLabel(forgettable.size max 1))
    forget.setDisable(forgettable.isEmpty)
    val members = view.selectedDeviceMembers
    addToGroup.getItems.setAll(view.addToGroupEntries(members)*)
    addToGroup.setDisable(members.isEmpty)
    editMembers.setDisable(!showingGroups || !sidebar.groups.canEditMembers.value)
    removeFromGroup.setDisable(!showingGroups || sidebar.groups.selectedMemberships.isEmpty)
    val groups = if showingGroups then sidebar.groups.selectedGroups else Seq.empty
    deleteGroup.setText(GroupsView.deleteLabel(groups.size max 1))
    deleteGroup.setDisable(groups.isEmpty)

  /** True if the Groups tab is selected. */
  private def showingGroups: Boolean =
    sidebar.groupsTab.selected.value

  /** Returns the text field that has the focus, if any. */
  private def text: Option[jfxsc.TextInputControl] =
    Option(getScene).flatMap(scene => Option(scene.getFocusOwner)).collect:
      case field: jfxsc.TextInputControl => field

  /** Returns the window this menu bar is in, if it is in one. */
  private def stage: Option[Stage] =
    Option(getScene).flatMap(scene => Option(scene.getWindow)).collect:
      case window: Stage => window

  /**
   * Turns the selected reachable lights on or off.
   *
   * @param enabled True to turn them on, false to turn them off.
   */
  private def switch(enabled: Boolean): Unit =
    sidebar.targets.filter(_.status.isDefined).foreach(light => changes(light.macAddress, Update.Enabled(enabled)))

/**
 * Definitions associated with the application's menu bar.
 */
private object AppMenuBar:

  /**
   * Creates a menu item.
   *
   * @param text        The text of the item, which is shown as it is.
   * @param accelerator The shortcut that chooses the item, in the form `KeyCombination` parses, if any.
   * @param action      What the item does.
   * @return The menu item.
   */
  private def item(text: String, accelerator: String = "")(action: => Unit): jfxsc.MenuItem =
    configure(jfxsc.MenuItem(text), accelerator, action)

  /**
   * Creates a menu item that is one of a set of choices.
   *
   * @param text        The text of the item, which is shown as it is.
   * @param accelerator The shortcut that chooses the item, in the form `KeyCombination` parses, if any.
   * @param action      What the item does.
   * @return The menu item.
   */
  private def radio(text: String, accelerator: String = "")(action: => Unit): jfxsc.RadioMenuItem =
    configure(jfxsc.RadioMenuItem(text), accelerator, action)

  /**
   * Sets up a menu item.
   *
   * @tparam I The type of menu item.
   * @param item        The menu item.
   * @param accelerator The shortcut that chooses the item, or empty for none.
   * @param action      What the item does.
   * @return The menu item.
   */
  private def configure[I <: jfxsc.MenuItem](item: I, accelerator: String, action: => Unit): I =
    item.setMnemonicParsing(false)
    if accelerator.nonEmpty then item.setAccelerator(KeyCombination.keyCombination(accelerator))
    item.setOnAction(_ => action)
    item

  /**
   * Creates a menu.
   *
   * @param text  The title of the menu.
   * @param items The items in the menu.
   * @return The menu.
   */
  private def menu(text: String, items: jfxsc.MenuItem*): jfxsc.Menu =
    val created = jfxsc.Menu(text)
    created.setMnemonicParsing(false)
    created.getItems.setAll(items*)
    created

  /** Creates a separator, which can only be in one menu. */
  private def separator: jfxsc.SeparatorMenuItem =
    jfxsc.SeparatorMenuItem()
