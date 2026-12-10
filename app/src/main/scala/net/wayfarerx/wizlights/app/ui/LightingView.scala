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
import scala.jdk.CollectionConverters.*
import scala.jdk.OptionConverters.*

import javafx.application.Platform
import javafx.beans.property.SimpleBooleanProperty
import javafx.beans.value.ChangeListener
import javafx.css.PseudoClass
import javafx.scene.control as jfxsc
import javafx.scene.input.{ContextMenuEvent, KeyCode, KeyEvent, MouseButton, MouseEvent}
import javafx.stage.Window
import javafx.util.converter.DefaultStringConverter

import scalafx.CoreIncludes.*
import scalafx.beans.property.{ReadOnlyObjectProperty, ReadOnlyObjectWrapper}
import scalafx.scene.control.TreeView

import model.{Group, Light, MacAddress, Room}
import VirtualGroup.Member
import VirtualGroup.Member.{GroupMember, LightMember, RoomMember}

/**
 * A tree view of lights, laid out by a subclass, whose selection can be controlled together.
 *
 * Subclasses describe the tree they show with [[layout]], as a tree of [[LightingView.Entry]]s, and the view keeps its
 * items in step with it whenever the lights or the [[Preferences]] change. Each entry has an ID that is unique within
 * the tree, and its item is kept for as long as an entry with that ID is laid out, wherever it is laid out. So an item
 * keeps its expansion and its place in the selection as it moves, and only items that were added, removed or moved
 * are touched.
 *
 * Each item is labeled with the name the user gave it, if any. Otherwise, rooms and groups are labeled "Room: " or
 * "Group: " followed by their ID, and lights by their MAC address. Each item shows an [[Emblem]] before its label, the
 * same one the light views show at the top of their cards: a light's own, and for anything else, that of every light
 * in it together. Each level is sorted with virtual groups first, then rooms, groups and lights, each by label,
 * ignoring case and comparing runs of digits as numbers, so "Group: 2" comes before "Group: 10".
 *
 * The lights this view knows are the ones that have been seen and the ones the [[Preferences]] describe, which are
 * shown before they are seen, without a status or settings. Each is placed by the room and group it reports, or else
 * by where it was last seen. A light that is unavailable, because it hasn't been seen or is unreachable, has its label
 * grayed out by the `unavailable` pseudo-class, but it can be selected like any other.
 *
 * When a single light is selected, it is held in [[selectedLight]] and its name, if it has one, in [[selectedName]].
 * When a single item that holds lights is selected instead, every light in it is held in [[selectedLights]] in the
 * order they appear, and its label in [[selectedGroupName]]. When several items are selected, every light they are or
 * contain is held in [[selectedLights]], in the order they appear and with each light only once, and
 * [[selectedGroupName]] says how many there are. Changing the tree can disturb the selection, so the selected items
 * are remembered before each change and selected again afterward if they are still in the tree. Pressing escape clears
 * the selection unless an item is being renamed.
 *
 * Double-clicking the label of an item renames it. Double-clicking anywhere else on its row, such as the disclosure
 * arrow or the space after the label, expands or collapses it as usual. The view is only editable while a rename is in
 * progress, so a single click on the selected item doesn't start one. Submitting a blank name, or the item's default
 * label, removes the name of a room, group or light; a virtual group keeps its name instead. Names are stored in the
 * [[Preferences]] under the key of what they name: `room-<room>` for rooms, `group-<room>-<group>` for groups,
 * `light-<MAC address>` for lights and `virtual-<id>` for virtual groups. So the same room, group or light has the same
 * name wherever it appears.
 *
 * Right-clicking the selection shows the menu from [[menuItems]], if it has any items. Subclasses can include
 * [[forgetItems]], which forgets the selected unavailable lights once the user confirms it: their names, where they
 * were last seen and their places in virtual groups are removed, and they leave both trees until they are seen again.
 *
 * This view is not thread-safe: like any other node, it must only be used on the JavaFX application thread.
 *
 * @param preferences The names and virtual groups to show.
 * @param onCreated   Called with the ID of a virtual group created from this view's menu, so it can be revealed.
 */
private[ui] abstract class LightingView(preferences: Preferences, onCreated: Int => Unit) extends TreeView[String]():

  import LightingView.*

  /** The hidden root of the tree. */
  private val rootItem = jfxsc.TreeItem[String]("Lighting")

  /** Every light that has been seen, by MAC address. */
  private val known = mutable.HashMap.empty[MacAddress, Light]

  /** The item of every entry in the tree, by the entry's ID. */
  private val items = mutable.HashMap.empty[String, Node]

  /** The menu shown when the selection is right-clicked, whose items are made each time it is shown. */
  private val menu = jfxsc.ContextMenu()

  /** The writable side of [[selectedLight]]. */
  private val selected = ReadOnlyObjectWrapper[Option[Light]](this, "selectedLight", None)

  /** The light whose item is the only one selected, or none if anything else is selected. */
  val selectedLight: ReadOnlyObjectProperty[Option[Light]] = selected.readOnlyProperty

  /** The writable side of [[selectedName]]. */
  private val selectedNaming = ReadOnlyObjectWrapper[Option[String]](this, "selectedName", None)

  /** The name of the light whose item is the only one selected, or none if it has no name or it isn't selected. */
  val selectedName: ReadOnlyObjectProperty[Option[String]] = selectedNaming.readOnlyProperty

  /** The writable side of [[selectedLights]]. */
  private val selectedMembers = ReadOnlyObjectWrapper[Seq[Light]](this, "selectedLights", Seq.empty[Light])

  /**
   * Every light in the only selected item that holds lights, or in all of several selected items, in the order they
   * appear and with each light only once. It is empty if nothing or only a light is selected.
   */
  val selectedLights: ReadOnlyObjectProperty[Seq[Light]] = selectedMembers.readOnlyProperty

  /** The writable side of [[selectedGroupName]]. */
  private val selectedGroupLabel = ReadOnlyObjectWrapper[Option[String]](this, "selectedGroupName", None)

  /**
   * The label of the only selected item that holds lights, or how many lights several selected items hold. It is none
   * if nothing or only a light is selected.
   */
  val selectedGroupName: ReadOnlyObjectProperty[Option[String]] = selectedGroupLabel.readOnlyProperty

  /** The functions to call after the tree or the selection changes. */
  private val observers = mutable.ArrayBuffer.empty[() => Unit]

  /** Whether the selection is being restored after a change, during which its changes are ignored. */
  private var restoring = false

  delegate.setRoot(rootItem)
  styleClass ++= Seq(Theme.StyleClass, StyleClass)
  stylesheets ++= Seq(Theme.Stylesheet, Stylesheet)
  showRoot = false
  rootItem.setExpanded(true)
  editable = false
  delegate.getSelectionModel.setSelectionMode(jfxsc.SelectionMode.MULTIPLE)
  delegate.setCellFactory(_ => NameCell())
  delegate.editingItemProperty.addListener((_, _, item) => if item == null then editable = false)
  delegate.setOnEditCommit(event => rename(event.getTreeItem, event.getNewValue))
  selectionModel().selectedItems.onChange((_, _) => if !restoring then refreshSelected())
  delegate.setContextMenu(menu)
  delegate.addEventFilter(ContextMenuEvent.CONTEXT_MENU_REQUESTED, event =>
    menu.getItems.setAll(menuItems*)
    if menu.getItems.isEmpty then event.consume()
  )
  delegate.setOnKeyPressed: event =>
    if delegate.getEditingItem == null then
      if event.getCode == KeyCode.ESCAPE then delegate.getSelectionModel.clearSelection()
      else keyPressed(event)
  preferences.onForgotten(macAddresses => known --= macAddresses)
  preferences.onChanged(() => refresh())

  /**
   * Updates lights, then the tree to match.
   *
   * @param lights The latest versions of the lights that changed.
   */
  def update(lights: Iterable[Light]): Unit =
    lights.foreach(light => known(light.macAddress) = light)
    refresh()

  /**
   * Selects the item of an entry and starts renaming it, once the tree has been laid out.
   *
   * @param id The ID of the entry to rename.
   */
  def edit(id: String): Unit =
    items.get(id).foreach: node =>
      Platform.runLater: () =>
        if isInTree(node) then
          val selection = delegate.getSelectionModel
          selection.clearSelection()
          selection.select(node)
          delegate.scrollTo(delegate.getRow(node))
          delegate.requestFocus()
          delegate.layout()
          editable = true
          delegate.edit(node)

  /**
   * Returns every light this view knows: those that have been seen, and those the preferences describe, which have no
   * status or settings until they are seen.
   *
   * @return The lights this view knows, by MAC address.
   */
  private[ui] final def lights: Map[MacAddress, Light] =
    preferences.describedLights.keys.map(macAddress => macAddress -> Light(macAddress, None, None)).toMap ++ known

  /**
   * Returns the lights to lay out, each with where it belongs: the room and group it reports, or else where it was last
   * seen. Lights with neither are only included if the preferences describe them.
   *
   * @return The lights to lay out, in no particular order.
   */
  protected final def placed: Seq[Placed] =
    val described = preferences.describedLights
    lights.values.toSeq.flatMap: light =>
      val placement = light.room.map(Placement(_, light.group)).orElse(described.get(light.macAddress).flatten)
      Option.when(placement.isDefined || described.contains(light.macAddress))(Placed(light, placement))

  /** Returns the entries to show at the top of the tree, in any order. */
  protected def layout: Seq[Entry]

  /** Returns the items of the menu shown when the selection is right-clicked, which isn't shown if there are none. */
  protected def menuItems: Seq[jfxsc.MenuItem]

  /**
   * Handles a key pressed while the tree has focus and nothing is being renamed, other than escape.
   *
   * @param event The key event.
   */
  protected def keyPressed(event: KeyEvent): Unit = ()

  /** Called after the tree or the selection changes. */
  protected def refreshed(): Unit = ()

  /** Returns the selected items, in the order they appear. */
  private[ui] final def selectedNodes: Seq[Node] =
    delegate.getSelectionModel.getSelectedItems.asScala.toSeq
      .collect { case node: Node => node }
      .sortBy(node => delegate.getRow(node))

  /** Returns the window that shows this view, if it is shown. */
  protected final def window: Option[Window] =
    Option(delegate.getScene).flatMap(scene => Option(scene.getWindow))

  /**
   * Returns the label of an entry: its name if it has one, otherwise its default label.
   *
   * @param kind What the entry shows.
   * @return The label of the entry.
   */
  protected final def labelOf(kind: Kind): String =
    preferences.name(kind.key).getOrElse(kind.defaultLabel)

  /**
   * Returns a menu item that renames the selected item, if only one is selected.
   *
   * @return A menu item that renames the selected item, or none.
   */
  protected final def renameItems: Seq[jfxsc.MenuItem] =
    selectedNodes match
      case Seq(node) => Seq(menuItem("Rename", edit(node.id)))
      case _ => Seq.empty

  /**
   * Returns a menu item that forgets the selected unavailable lights, if any are selected.
   *
   * @return A menu item that forgets the selected unavailable lights, or none.
   */
  protected final def forgetItems: Seq[jfxsc.MenuItem] =
    val unavailable = forgettable
    if unavailable.isEmpty then Seq.empty else Seq(menuItem(forgetLabel(unavailable.size), forget(unavailable)))

  /** Returns the MAC addresses of the selected unavailable lights, which can be forgotten. */
  private[ui] final def forgettable: Seq[MacAddress] =
    selectedNodes
      .filter(_.unavailable.get)
      .flatMap(_.entry.light)
      .map(_.macAddress)
      .distinct

  /** Forgets the selected unavailable lights, if any, once the user confirms it. */
  private[ui] final def forgetSelected(): Unit =
    val unavailable = forgettable
    if unavailable.nonEmpty then forget(unavailable)

  /**
   * Forgets lights once the user confirms it.
   *
   * @param macAddresses The MAC addresses of the lights to forget.
   */
  private def forget(macAddresses: Seq[MacAddress]): Unit =
    val names = macAddresses.map(macAddress => labelOf(Kind.Device(LightMember(macAddress))))
    val one = names.sizeIs == 1
    val confirmed = confirm(
      window,
      if one then "Forget Light" else "Forget Lights",
      if one then s"Forget the light \u201c${names.head}\u201d?" else s"Forget ${names.size} lights?",
      if one then
        "Its name, where it was last seen and its places in groups are removed. If it's found on the network " +
          "again, it appears with no name."
      else
        "Their names, where they were last seen and their places in groups are removed. If they're found on the " +
          "network again, they appear with no names.",
      "Forget"
    )
    if confirmed then preferences.forget(macAddresses)

  /**
   * Returns a menu that adds rooms, groups and lights to a virtual group, or to a new one, if there are any to add.
   *
   * @param members The rooms, groups and lights to add.
   * @return A menu that adds the members to a virtual group, or none.
   */
  protected final def addToGroupItems(members: Seq[Member]): Seq[jfxsc.MenuItem] =
    if members.isEmpty then Seq.empty
    else
      val add = jfxsc.Menu("Add to Group")
      add.setMnemonicParsing(false)
      add.getItems.setAll(addToGroupEntries(members)*)
      Seq(add)

  /**
   * Returns the items of a menu that adds rooms, groups and lights to a virtual group: one per virtual group, then one
   * that creates a new virtual group with them.
   *
   * @param members The rooms, groups and lights to add.
   * @return The items of the menu.
   */
  private[ui] final def addToGroupEntries(members: Seq[Member]): Seq[jfxsc.MenuItem] =
    val groups = preferences.virtualGroups.sortBy(_.name)(using NaturalOrdering)
    groups.map(group => menuItem(group.name, preferences.addMembers(group.id, members))) ++
      Option.when(groups.nonEmpty)(jfxsc.SeparatorMenuItem()) :+
      menuItem("New Group", createGroup(members))

  /** Returns the rooms, groups and lights that are selected, or that the selected items show. */
  private[ui] final def selectedDeviceMembers: Seq[Member] =
    selectedNodes.flatMap(_.member).distinct

  /** Creates a virtual group with the selected rooms, groups and lights, and reveals it so it can be renamed. */
  private[ui] final def createGroupFromSelection(): Unit =
    createGroup(selectedDeviceMembers)

  /** Returns true if exactly one item is selected, so it can be renamed. */
  private[ui] final def canRename: Boolean =
    selectedNodes.sizeIs == 1

  /** Starts renaming the selected item, if only one is selected. */
  private[ui] final def renameSelected(): Unit =
    selectedNodes match
      case Seq(node) => edit(node.id)
      case _ => ()

  /** Selects every item that is shown. */
  private[ui] final def selectAll(): Unit =
    delegate.getSelectionModel.selectAll()

  /** Clears the selection. */
  private[ui] final def clearSelection(): Unit =
    delegate.getSelectionModel.clearSelection()

  /**
   * Expands or collapses every item that can hold others.
   *
   * @param expanded True to expand them, false to collapse them.
   */
  private[ui] final def expandAll(expanded: Boolean): Unit =
    items.values.filterNot(_.isLight).foreach(_.setExpanded(expanded))

  /**
   * Adds a function to call after the tree or the selection changes.
   *
   * @param observer The function to call.
   */
  private[ui] final def onRefreshed(observer: () => Unit): Unit =
    observers += observer

  /**
   * Creates a virtual group and reveals it so it can be renamed.
   *
   * @param members The rooms, groups and lights in the new virtual group.
   */
  protected final def createGroup(members: Seq[Member]): Unit =
    onCreated(preferences.createGroup(members).id)

  /**
   * Brings the tree in step with its layout, the lights and the preferences.
   *
   * Every entry's item is found, or created if it is new, and given its entry, label and emblem. Then items are
   * removed from every parent that shouldn't hold them, before any are added, so an item is never held by two parents
   * at once. Then each parent's children are put in order, moving only the items that are out of place. Items whose
   * entries are gone are forgotten.
   */
  protected final def refresh(): Unit =
    val remembered = delegate.getSelectionModel.getSelectedItems.asScala.toList
    val wanted = mutable.HashMap.empty[jfxsc.TreeItem[String], Seq[jfxsc.TreeItem[String]]]
    val seen = mutable.HashSet.empty[String]

    def build(entries: Seq[Entry]): Seq[Node] =
      entries.map: entry =>
        val node = items.getOrElseUpdate(entry.id, Node(entry))
        seen += entry.id
        node.entry = entry
        val label = labelOf(entry.kind)
        if node.getValue != label && (delegate.getEditingItem ne node) then node.setValue(label)
        wanted(node) = build(entry.children)
        node.emblem.show(lightsIn(entry).flatMap(_.status))
        node.unavailable.set(entry.light.exists(_.status.isEmpty))
        node

    wanted(rootItem) = build(sort(layout, labelOf))
    var changed = false
    (rootItem +: items.values.toSeq).foreach: parent =>
      val keep = wanted.getOrElse(parent, Seq.empty).toSet
      if parent.getChildren.removeIf(child => !keep.contains(child)) then changed = true
    wanted.foreach: (parent, children) =>
      val current = parent.getChildren
      if !current.asScala.corresponds(children)(_ eq _) then
        changed = true
        children.zipWithIndex.foreach: (child, index) =>
          if index >= current.size || (current.get(index) ne child) then
            current.remove(child)
            current.add(index, child)
    items.filterInPlace((id, _) => seen(id))
    if changed then restore(remembered)
    refreshSelected()

  /**
   * Updates [[selectedLight]], [[selectedName]], [[selectedLights]] and [[selectedGroupName]] to match the selected
   * items.
   *
   * Each is only set when its value changes, so a heartbeat that reports the same light again doesn't make the views
   * bound to them update.
   */
  private def refreshSelected(): Unit =
    val chosen = selectedNodes
    val only = chosen match
      case Seq(node) => Some(node)
      case _ => None
    val item = only.filter(_.isLight)
    val name = item.flatMap(node => preferences.name(node.entry.kind.key))
    if selectedNaming.value != name then selectedNaming.value = name
    val light = item.flatMap(_.entry.light)
    if selected.value != light then selected.value = light
    val (members, label) = only match
      case Some(node) if !node.isLight => (lightsIn(node.entry), Some(labelOf(node.entry.kind)))
      case Some(_) => (Seq.empty[Light], None)
      case None if chosen.isEmpty => (Seq.empty[Light], None)
      case None =>
        val found = chosen.flatMap(node => lightsIn(node.entry)).distinctBy(_.macAddress)
        (found, Some(if found.sizeIs == 1 then "1 light selected" else s"${found.size} lights selected"))
    if selectedMembers.value != members then selectedMembers.value = members
    if selectedGroupLabel.value != label then selectedGroupLabel.value = label
    refreshed()
    observers.foreach(_())

  /**
   * Renames what a tree item shows, if its name changed.
   *
   * The item shows its new label right away, but the preferences are changed once the edit has finished, so moving
   * the item to where its new label belongs doesn't disturb the edit while the tree view completes it.
   *
   * @param item  The tree item to rename.
   * @param input The name the user entered.
   */
  private def rename(item: jfxsc.TreeItem[String], input: String): Unit = item match
    case node: Node =>
      val kind = node.entry.kind
      val entered = Option(input).map(_.trim).filter(_.nonEmpty)
      val name = kind match
        case Kind.Virtual(_) => entered.orElse(preferences.name(kind.key))
        case Kind.Device(_) => entered.filter(_ != kind.defaultLabel)
      node.setValue(name.getOrElse(kind.defaultLabel))
      if preferences.name(kind.key) != name then Platform.runLater(() => preferences.rename(kind.key, name))
    case _ => ()

  /**
   * Selects items again after the tree has changed, leaving out any that are no longer in the tree.
   *
   * The selection is only rebuilt if it differs from the items that are still in the tree, and the changes made while
   * rebuilding it are ignored, so callers refresh the selected lights once afterward.
   *
   * @param remembered The items that were selected before the change.
   */
  private def restore(remembered: List[jfxsc.TreeItem[String]]): Unit =
    val selection = delegate.getSelectionModel
    val kept = remembered.filter(isInTree)
    val current = selection.getSelectedItems.asScala.toList
    if current.size != kept.size || current.zip(kept).exists(_ ne _) then
      restoring = true
      try
        selection.clearSelection()
        kept.foreach(item => selection.select(item))
      finally restoring = false

  /**
   * Returns true if an item is in this tree.
   *
   * @param item The item to look for.
   * @return True if the item descends from the root of this tree.
   */
  private def isInTree(item: jfxsc.TreeItem[String]): Boolean =
    Iterator.iterate(item)(_.getParent).takeWhile(_ != null).contains(rootItem)

  /**
   * A tree cell that renames its item when the label is double-clicked. It has the `unavailable` pseudo-class while its
   * item shows an unavailable light, and the `top-level` pseudo-class while its item holds others and is at the top
   * of the tree.
   *
   * Both the press and the release of the double click are consumed, because the cell's behavior acts on the press if
   * the item wasn't selected and on the release if it was.
   */
  private final class NameCell extends jfxsc.cell.TextFieldTreeCell[String](DefaultStringConverter()):

    /** The item whose availability this cell shows, if any. */
    private var watched: Option[Node] = None

    /** Updates the pseudo-class when the availability of the watched item changes. */
    private val availability: ChangeListener[java.lang.Boolean] = (_, _, _) => showAvailability()

    /* Watch the availability of the item this cell shows. */
    override def updateItem(item: String, empty: Boolean): Unit =
      super.updateItem(item, empty)
      val current = if empty then None else getTreeItem match
        case node: Node => Some(node)
        case _ => None
      if current != watched then
        watched.foreach(_.unavailable.removeListener(availability))
        current.foreach(_.unavailable.addListener(availability))
        watched = current
      showAvailability()
      pseudoClassStateChanged(TopLevel, watched.exists(node => !node.isLight && (node.getParent eq rootItem)))

    /** Sets the `unavailable` pseudo-class if the watched item shows an unavailable light. */
    private def showAvailability(): Unit =
      pseudoClassStateChanged(Unavailable, watched.exists(_.unavailable.get))

    addEventFilter(MouseEvent.MOUSE_PRESSED, event => if isRename(event) then event.consume())
    addEventFilter(MouseEvent.MOUSE_RELEASED, event => if isRename(event) then
      event.consume()
      LightingView.this.editable = true
      getTreeView.edit(getTreeItem)
    )

    /**
     * Returns true if a mouse event is part of a double click on the label of an item that isn't being edited.
     *
     * @param event The mouse event to check.
     * @return True if the event should rename the item.
     */
    private def isRename(event: MouseEvent): Boolean =
      event.getButton == MouseButton.PRIMARY && event.getClickCount == 2 && !isEmpty && !isEditing &&
        getTreeItem != null && isOnLabel(event)

    /**
     * Returns true if a mouse event is horizontally within the text of this cell's label, give or take a few pixels.
     *
     * The text is found by its `text` style class, which the default cell skin gives it. If a skin doesn't, any point
     * after the disclosure arrow counts as the label, so renaming still works and the arrow still expands and collapses.
     *
     * @param event The mouse event to check.
     * @return True if the event is on the label.
     */
    private def isOnLabel(event: MouseEvent): Boolean =
      Option(lookup(".text")).filter(_.isVisible) match
        case Some(text) =>
          val bounds = text.localToScene(text.getBoundsInLocal)
          event.getSceneX >= bounds.getMinX - LabelSlack && event.getSceneX <= bounds.getMaxX + LabelSlack
        case None =>
          Option(getDisclosureNode).filter(_.isVisible).forall: arrow =>
            event.getSceneX > arrow.localToScene(arrow.getBoundsInLocal).getMaxX

/**
 * Definitions associated with lighting views.
 */
object LightingView:

  /** The width and height of the emblem before the label of each item. */
  private val EmblemSize = Theme.scaled(18)

  /** The style class of a tree of lights, whose styles are in [[Stylesheet]]. */
  private[ui] val StyleClass = "light-tree"

  /** The stylesheet of the trees of lights and their right-click menus. */
  private[ui] val Stylesheet: String = getClass.getResource("LightingView.css").toExternalForm

  /** The pseudo-class of a cell whose item shows an unavailable light. */
  private val Unavailable = PseudoClass.getPseudoClass("unavailable")

  /** The pseudo-class of a cell whose item holds others and is at the top of the tree: a room or virtual group. */
  private val TopLevel = PseudoClass.getPseudoClass("top-level")

  /** How many pixels beyond either end of a label a double click still renames its item. */
  private val LabelSlack = 4.0

  /** The runs of digits and of other characters in a label. */
  private val Chunks = "\\d+|\\D+".r

  /** Orders labels ignoring case, comparing runs of digits by their numeric value. */
  private[ui] val NaturalOrdering: Ordering[String] = (left, right) =>
    val pairs = Chunks.findAllIn(left.toLowerCase).zipAll(Chunks.findAllIn(right.toLowerCase), "", "")
    pairs
      .map: (l, r) =>
        if l.nonEmpty && r.nonEmpty && l.head.isDigit && r.head.isDigit then BigInt(l).compare(BigInt(r))
        else l.compareTo(r)
      .find(_ != 0)
      .getOrElse(left.compareTo(right))

  /**
   * Lays out lights by room and group: rooms contain groups followed by lights, and groups contain lights. Lights
   * without a placement are laid out after the rooms. No room or group is ever empty.
   *
   * @param lights The lights to lay out, with where each belongs.
   * @param prefix The prefix of the IDs of the entries, which keeps them unique when the same lights are laid out in
   *               more than one place.
   * @return The rooms that hold the lights, and the lights without a placement.
   */
  private[ui] def topology(lights: Iterable[Placed], prefix: String = ""): Seq[Entry] =
    val all = lights.toSeq
    val rooms = all
      .flatMap(placed => placed.placement.map(_.room -> placed))
      .groupMap(_._1)(_._2)
      .toSeq
      .map((room, inRoom) => roomEntry(prefix, room, inRoom))
    rooms ++ all.filter(_.placement.isEmpty).map(placed => lightEntry(prefix, placed.light))

  /**
   * Lays out a room: its groups, followed by its lights that aren't in a group.
   *
   * @param prefix The prefix of the IDs of the entries.
   * @param room   The ID of the room.
   * @param lights The lights placed in the room.
   * @return The room's entry.
   */
  private[ui] def roomEntry(prefix: String, room: Room, lights: Seq[Placed]): Entry =
    val groups = lights
      .flatMap(placed => placed.placement.flatMap(_.group).map(_ -> placed.light))
      .groupMap(_._1)(_._2)
      .toSeq
      .map((group, inGroup) => groupEntry(prefix, room, group, inGroup))
    val ungrouped = lights.filter(_.placement.forall(_.group.isEmpty)).map(placed => lightEntry(prefix, placed.light))
    entry(prefix, Member.RoomMember(room), None, groups ++ ungrouped)

  /**
   * Lays out a group within a room.
   *
   * @param prefix The prefix of the IDs of the entries.
   * @param room   The ID of the room the group is in.
   * @param group  The ID of the group.
   * @param lights The lights in the group.
   * @return The group's entry.
   */
  private[ui] def groupEntry(prefix: String, room: Room, group: Group, lights: Seq[Light]): Entry =
    entry(prefix, Member.GroupMember(room, group), None, lights.map(lightEntry(prefix, _)))

  /**
   * Lays out a light.
   *
   * @param prefix The prefix of the IDs of the entries.
   * @param light  The light, which has no status or settings if it hasn't been seen.
   * @return The light's entry.
   */
  private[ui] def lightEntry(prefix: String, light: Light): Entry =
    entry(prefix, Member.LightMember(light.macAddress), Some(light), Seq.empty)

  /**
   * Creates the entry of a room, group or light.
   *
   * @param prefix   The prefix of the entry's ID.
   * @param member   The room, group or light the entry shows.
   * @param light    The light the entry shows, if it shows one.
   * @param children The entries the entry holds.
   * @return The entry.
   */
  private def entry(prefix: String, member: Member, light: Option[Light], children: Seq[Entry]): Entry =
    Entry(prefix + member.key, Kind.Device(member), light, children)

  /**
   * Sorts entries and everything in them: virtual groups first, then rooms, groups and lights, each by label and
   * finally by key.
   *
   * @param entries The entries to sort.
   * @param labelOf Returns the label of an entry.
   * @return The sorted entries.
   */
  private[ui] def sort(entries: Seq[Entry], labelOf: Kind => String): Seq[Entry] =
    entries
      .map(entry => entry.copy(children = sort(entry.children, labelOf)))
      .sortWith: (left, right) =>
        val rank = Integer.compare(left.kind.rank, right.kind.rank)
        if rank != 0 then rank < 0
        else
          val label = NaturalOrdering.compare(labelOf(left.kind), labelOf(right.kind))
          if label != 0 then label < 0 else left.id < right.id

  /**
   * Returns every light an entry is or holds, in the order they appear and with each light only once.
   *
   * @param entry The entry to search.
   * @return The lights in the entry.
   */
  private def lightsIn(entry: Entry): Seq[Light] =
    def all(current: Entry): Seq[Light] = current.light.toSeq ++ current.children.flatMap(all)
    all(entry).distinctBy(_.macAddress)

  /**
   * Creates a menu item.
   *
   * @param text   The text of the item, which is shown as it is.
   * @param action What the item does.
   * @return The menu item.
   */
  private[ui] def menuItem(text: String, action: => Unit): jfxsc.MenuItem =
    val item = jfxsc.MenuItem(text)
    item.setMnemonicParsing(false)
    item.setOnAction(_ => action)
    item

  /**
   * Returns the label of the action that forgets lights.
   *
   * @param count How many lights it forgets.
   * @return The label of the action.
   */
  private[ui] def forgetLabel(count: Int): String =
    if count == 1 then "Forget Light…" else s"Forget $count Lights…"

  /**
   * Asks the user to confirm an action that can't be undone.
   *
   * @param owner   The window the question belongs to, if any.
   * @param title   The title of the question's window.
   * @param header  The question.
   * @param content What the action does.
   * @param action  The label of the button that confirms the action.
   * @return True if the user confirmed.
   */
  private[ui] def confirm(
    owner: Option[Window],
    title: String,
    header: String,
    content: String,
    action: String
  ): Boolean =
    val confirmation = jfxsc.ButtonType(action, jfxsc.ButtonBar.ButtonData.OK_DONE)
    val alert = jfxsc.Alert(jfxsc.Alert.AlertType.CONFIRMATION)
    alert.setTitle(title)
    alert.setHeaderText(header)
    alert.setContentText(content)
    alert.getButtonTypes.setAll(confirmation, jfxsc.ButtonType.CANCEL)
    owner.foreach(window => alert.initOwner(window))
    alert.showAndWait().toScala.contains(confirmation)

  /**
   * Joins sections of menu items, leaving out empty ones and separating the rest.
   *
   * @param groups The sections of menu items.
   * @return The menu items, with separators between the sections.
   */
  private[ui] def sections(groups: Seq[jfxsc.MenuItem]*): Seq[jfxsc.MenuItem] =
    groups.filter(_.nonEmpty).flatMap(section => jfxsc.SeparatorMenuItem() +: section).drop(1)

  /**
   * What an entry shows.
   */
  private[ui] enum Kind:

    /**
     * A virtual group.
     *
     * @param id The ID of the virtual group.
     */
    case Virtual(id: Int)

    /**
     * A room, group or light.
     *
     * @param member The room, group or light.
     */
    case Device(member: Member)

    /** The key this entry's name is stored under. */
    def key: String = this match
      case Virtual(id) => VirtualGroup.nameKey(id)
      case Device(member) => member.key

    /** The label of this entry when it has no name. */
    def defaultLabel: String = this match
      case Virtual(_) => "Untitled Group"
      case Device(RoomMember(room)) => s"Room: $room"
      case Device(GroupMember(_, group)) => s"Group: $group"
      case Device(LightMember(macAddress)) => macAddress

    /** Where this entry sorts among its siblings: virtual groups, then rooms, groups and lights. */
    def rank: Int = this match
      case Virtual(_) => 0
      case Device(RoomMember(_)) => 1
      case Device(GroupMember(_, _)) => 2
      case Device(LightMember(_)) => 3

  /**
   * An item to show in the tree.
   *
   * @param id       The ID of the entry, unique within the tree.
   * @param kind     What the entry shows.
   * @param light    The light the entry shows, if it shows one that has been seen.
   * @param children The entries this entry holds, in any order.
   */
  private[ui] final case class Entry(id: String, kind: Kind, light: Option[Light], children: Seq[Entry])

  /**
   * A light and where it belongs in the tree.
   *
   * @param light     The light.
   * @param placement The room and group the light belongs in, or none if it doesn't belong in one.
   */
  private[ui] final case class Placed(light: Light, placement: Option[Placement])

  /**
   * The tree item of an entry, which shows an emblem before its label. Items that can hold others start expanded.
   *
   * @param initial The entry when the item was created.
   */
  private[ui] final class Node(initial: Entry) extends jfxsc.TreeItem[String](initial.kind.defaultLabel):

    /** The ID of the entry this item shows. */
    val id: String = initial.id

    /** The latest version of the entry this item shows. */
    var entry: Entry = initial

    /** The emblem that shows what the lights of this item look like. */
    val emblem: Emblem = Emblem(EmblemSize)

    /** True while this item shows a light that hasn't been seen or is unreachable. */
    val unavailable: SimpleBooleanProperty = SimpleBooleanProperty(false)

    setGraphic(emblem.delegate)
    setExpanded(!isLight)

    /** True if this item shows a light. */
    def isLight: Boolean = entry.kind match
      case Kind.Device(LightMember(_)) => true
      case _ => false

    /** The room, group or light this item shows, if it shows one. */
    def member: Option[Member] = entry.kind match
      case Kind.Device(member) => Some(member)
      case _ => None

    /** The ID of the virtual group this item shows, if it shows one. */
    def virtualGroup: Option[Int] = entry.kind match
      case Kind.Virtual(id) => Some(id)
      case _ => None

    /** The ID of the virtual group this item is directly in, if it is directly in one. */
    def owner: Option[Int] = getParent match
      case parent: Node => parent.virtualGroup
      case _ => None

    /** The ID of the virtual group this item shows or is somewhere in, if any. */
    def enclosingGroup: Option[Int] =
      Iterator.iterate[jfxsc.TreeItem[String]](this)(_.getParent)
        .takeWhile(_ != null)
        .collect { case node: Node => node.virtualGroup }
        .collectFirst { case Some(id) => id }
