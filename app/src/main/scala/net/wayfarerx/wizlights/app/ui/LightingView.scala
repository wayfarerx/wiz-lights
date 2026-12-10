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

import javafx.application.Platform
import javafx.scene.control as jfxsc
import javafx.scene.input.{MouseButton, MouseEvent}
import javafx.util.converter.DefaultStringConverter

import scalafx.CoreIncludes.*
import scalafx.beans.property.{ReadOnlyObjectProperty, ReadOnlyObjectWrapper}
import scalafx.scene.control.{TreeItem, TreeView}

import model.{Group, Light, MacAddress, Room}

/**
 * A tree view that shows the topology of the lights known to the application.
 *
 * The (hidden) root contains rooms, rooms contain groups followed by lights, and groups contain lights. Each item is
 * labeled with the name the user gave it, if any. Otherwise, rooms and groups are labeled "Room: " or "Group: " followed
 * by their ID, and lights by their MAC address. Each item shows an [[Emblem]] before its label, the same one the light
 * views show at the top of their cards: a light's own, and for a room or group, that of every light in it together.
 * Each level is sorted by label, ignoring case and comparing runs of
 * digits as numbers, so "Group: 2" comes before "Group: 10". An item moves to its new place when it is renamed.
 *
 * The view starts empty and only changes when [[update]] is called. Rooms and groups are created when their first
 * light arrives and removed when their last light leaves, so none are ever empty. A light whose room or group changes
 * keeps its tree item, which is moved to its new place. A light without a room isn't shown.
 *
 * When a single light is selected, it is held in [[selectedLight]], which follows both the selection and updates to
 * that light, and its name, if it has one, is held in [[selectedName]]. When a single room or group is selected
 * instead, every light in it, including the lights in a room's groups, is held in [[selectedLights]] in the order they
 * appear, and its label in [[selectedGroupName]]. When several items are selected, every light they are or contain is
 * held in [[selectedLights]], in the order they appear and with each light only once, and [[selectedGroupName]] says
 * how many there are. Moving items can disturb the selection, so the selected items are remembered before each move
 * and selected again afterward if they are still in the tree.
 *
 * Double-clicking the label of an item renames it. Double-clicking anywhere else on its row, such as the disclosure
 * arrow or the space after the label, expands or collapses it as usual. The view is only editable while a rename is in
 * progress, so a single click on the selected item doesn't start one. Submitting a blank name, or the item's default
 * label, removes its name. Each name is stored under a key: `room-<room>` for rooms, `group-<room>-<group>` for groups
 * and `light-<MAC address>` for lights. A name is kept when its item leaves the tree and used again if it returns.
 *
 * This view is not thread-safe: like any other node, it must only be used on the JavaFX application thread.
 *
 * @param rootItem     The hidden root of the tree.
 * @param initialNames The names to label items with, by key.
 * @param onRename     Called with an item's key and its new name, or none if its name was removed.
 */
class LightingView private (
  rootItem: TreeItem[String],
  initialNames: Map[String, String],
  onRename: (String, Option[String]) => Unit
) extends TreeView[String](rootItem):

  import LightingView.*

  /**
   * Creates an empty lighting view.
   *
   * @param names    The names to label items with, by key.
   * @param onRename Called with an item's key and its new name, or none if its name was removed.
   */
  def this(names: Map[String, String] = Map.empty, onRename: (String, Option[String]) => Unit = (_, _) => ()) =
    this(TreeItem[String]("Lighting"), names, onRename)

  showRoot = false
  rootItem.expanded = true
  editable = false
  delegate.setCellFactory(_ => NameCell())
  delegate.editingItemProperty.addListener((_, _, item) => if item == null then editable = false)
  delegate.setOnEditCommit(event => rename(event.getTreeItem, event.getNewValue))

  /** The names the user has given to items, by key. */
  private val names = mutable.HashMap.from(initialNames)

  /** The rooms that are shown, by ID. */
  private val rooms = mutable.HashMap.empty[Room, RoomNode]

  /** Every light that has been seen, shown or not, by MAC address. */
  private val lights = mutable.HashMap.empty[MacAddress, LightNode]

  /** Every light that has been seen and every room and group that is shown, by the JavaFX tree item that shows it. */
  private val nodes = mutable.HashMap.empty[jfxsc.TreeItem[String], Node]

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
   * Every light in the only selected room or group, or in all of several selected items, in the order they appear and
   * with each light only once. It is empty if nothing or only a light is selected.
   */
  val selectedLights: ReadOnlyObjectProperty[Seq[Light]] = selectedMembers.readOnlyProperty

  /** The writable side of [[selectedGroupName]]. */
  private val selectedGroupLabel = ReadOnlyObjectWrapper[Option[String]](this, "selectedGroupName", None)

  /**
   * The label of the only selected room or group, or how many lights several selected items hold. It is none if
   * nothing or only a light is selected.
   */
  val selectedGroupName: ReadOnlyObjectProperty[Option[String]] = selectedGroupLabel.readOnlyProperty

  /** Whether the selection is being restored after a move, during which its changes are ignored. */
  private var restoring = false

  selectionModel().selectedItems.onChange((_, _) => if !restoring then refreshSelected())

  /**
   * Places a light in the tree according to its room and group.
   *
   * @param light The light to place.
   */
  def update(light: Light): Unit =
    val node = lights.getOrElseUpdate(light.macAddress, register(LightNode(light)))
    node.light = light
    val target = light.room.map(Location(_, light.group))
    if node.location != target then
      val remembered = selectionModel().getSelectedItems.asScala.toList
      val previous = node.location
      previous.foreach(detach(node, _))
      target.foreach(attach(node, _))
      node.location = target
      previous.foreach(prune)
      restore(remembered)
      refreshEmblems(node, previous)
    else refreshEmblems(node, None)
    refreshSelected()

  /**
   * Updates the emblem of a light, and those of the rooms and groups it is in and has just left.
   *
   * @param node     The light whose emblems to update.
   * @param previous Where the light was before it moved, if it just moved.
   */
  private def refreshEmblems(node: LightNode, previous: Option[Location]): Unit =
    node.emblem.show(node.light.status.toSeq)
    (node.location.toSeq ++ previous).flatMap(containersAt).distinct.foreach: container =>
      container.emblem.show(lightsIn(container.delegate).flatMap(_.status))

  /**
   * Returns the room and, if it has one, the group at a location, if they are shown.
   *
   * @param location The location to look up.
   * @return The room and group at the location that are shown.
   */
  private def containersAt(location: Location): Seq[Container] =
    rooms.get(location.room).toSeq.flatMap(room => room +: location.group.flatMap(room.groups.get).toSeq)

  /**
   * Updates [[selectedLight]], [[selectedName]], [[selectedLights]] and [[selectedGroupName]] to match the selected
   * items.
   *
   * Each is only set when its value changes, so a heartbeat that reports the same light again doesn't make the views
   * bound to them update.
   */
  private def refreshSelected(): Unit =
    val chosen = selectionModel().getSelectedItems.asScala.toSeq
      .filter(_ != null)
      .sortBy(delegate.getRow)
      .flatMap(nodes.get)
    val only = chosen match
      case Seq(node) => Some(node)
      case _ => None
    val item = only.collect { case light: LightNode => light }
    val name = item.flatMap(light => names.get(light.key))
    if selectedNaming.value != name then selectedNaming.value = name
    val light = item.map(_.light)
    if selected.value != light then selected.value = light
    val (members, label) = only match
      case Some(container: Container) => (lightsIn(container.delegate), Some(labelOf(container)))
      case Some(_) => (Seq.empty[Light], None)
      case None if chosen.isEmpty => (Seq.empty[Light], None)
      case None =>
        val found = chosen
          .flatMap:
            case light: LightNode => Seq(light.light)
            case container => lightsIn(container.delegate)
          .distinctBy(_.macAddress)
        (found, Some(if found.sizeIs == 1 then "1 light selected" else s"${found.size} lights selected"))
    if selectedMembers.value != members then selectedMembers.value = members
    if selectedGroupLabel.value != label then selectedGroupLabel.value = label

  /**
   * Returns every light under a tree item, in the order they appear.
   *
   * @param item The tree item to search.
   * @return The lights under the item.
   */
  private def lightsIn(item: jfxsc.TreeItem[String]): Seq[Light] =
    item.getChildren.asScala.toSeq.flatMap: child =>
      nodes.get(child) match
        case Some(light: LightNode) => Seq(light.light)
        case _ => lightsIn(child)

  /**
   * Labels a new node and remembers it by its tree item.
   *
   * @tparam N The type of node.
   * @param node The node to register.
   * @return The node.
   */
  private def register[N <: Node](node: N): N =
    node.value = labelOf(node)
    nodes(node.delegate) = node
    node

  /**
   * Returns the label of a node: its name if it has one, otherwise its default label.
   *
   * @param node The node to label.
   * @return The label of the node.
   */
  private def labelOf(node: Node): String =
    names.getOrElse(node.key, node.defaultLabel)

  /**
   * Renames the item a tree item shows, notifying [[onRename]] if its name changed.
   *
   * If the new label belongs somewhere else among the item's siblings, the item is moved there once the edit has
   * finished, so the edit isn't disturbed while the tree view completes it.
   *
   * @param item  The tree item to rename.
   * @param input The name the user entered, which removes the item's name if it is blank or the default label.
   */
  private def rename(item: jfxsc.TreeItem[String], input: String): Unit =
    nodes.get(item).foreach: node =>
      val name = Option(input).map(_.trim).filter(n => n.nonEmpty && n != node.defaultLabel)
      if names.get(node.key) != name then
        name match
          case Some(n) => names(node.key) = n
          case None => names -= node.key
        onRename(node.key, name)
        refreshSelected()
      node.value = labelOf(node)
      Platform.runLater(() => resort(node))

  /**
   * Moves a node to where its label belongs among its siblings, keeping the selection.
   *
   * @param node The node to move.
   */
  private def resort(node: Node): Unit =
    Option(node.delegate.getParent).foreach: parent =>
      val children = parent.getChildren
      val current = children.indexOf(node.delegate)
      val target = position(children.asScala.filter(_ ne node.delegate), node)
      if current != target then
        val remembered = selectionModel().getSelectedItems.asScala.toList
        children.remove(node.delegate)
        children.add(target, node.delegate)
        restore(remembered)
        refreshSelected()

  /**
   * Returns where a node belongs among sibling tree items, which must not include it.
   *
   * @param siblings The tree items to place the node among, in order.
   * @param node     The node to place.
   * @return The index the node belongs at.
   */
  private def position(siblings: collection.Seq[jfxsc.TreeItem[String]], node: Node): Int =
    val index = siblings.indexWhere(sibling => nodes.get(sibling).exists(compare(node, _) < 0))
    if index < 0 then siblings.size else index

  /**
   * Adds a node to the children of a tree item, where its label belongs.
   *
   * @param parent The tree item to add the node to.
   * @param node   The node to add.
   */
  private def insert(parent: jfxsc.TreeItem[String], node: Node): Unit =
    parent.getChildren.add(position(parent.getChildren.asScala, node), node.delegate)

  /**
   * Compares two sibling nodes: groups come before lights, then nodes are compared by label and finally by key.
   *
   * @param left  The first node.
   * @param right The second node.
   * @return A negative number, zero or a positive number if the first node comes before, with or after the second.
   */
  private def compare(left: Node, right: Node): Int =
    val rank = Integer.compare(rankOf(left), rankOf(right))
    if rank != 0 then rank
    else
      val label = NaturalOrdering.compare(labelOf(left), labelOf(right))
      if label != 0 then label else left.key.compareTo(right.key)

  /**
   * Returns the rank of a node among its siblings: lights come after rooms and groups.
   *
   * @param node The node to rank.
   * @return The rank of the node.
   */
  private def rankOf(node: Node): Int = node match
    case _: LightNode => 1
    case _ => 0

  /**
   * Selects items again after the tree has changed, leaving out any that are no longer in the tree.
   *
   * The selection is only rebuilt if it differs from the items that are still in the tree, and the changes made while
   * rebuilding it are ignored, so callers refresh the selected lights once afterward.
   *
   * @param remembered The items that were selected before the change.
   */
  private def restore(remembered: List[jfxsc.TreeItem[String]]): Unit =
    val selection = selectionModel()
    val kept = remembered.filter(isInTree)
    val current = selection.getSelectedItems.asScala.toList
    if current.size != kept.size || current.zip(kept).exists(_ ne _) then
      restoring = true
      try
        selection.clearSelection()
        kept.foreach(selection.select)
      finally restoring = false

  /**
   * Returns true if an item is in this tree.
   *
   * @param item The item to look for.
   * @return True if the item descends from the root of this tree.
   */
  private def isInTree(item: jfxsc.TreeItem[String]): Boolean =
    Iterator.iterate(item)(_.getParent).takeWhile(_ != null).contains(rootItem.delegate)

  /**
   * Adds a light's item to the room or group at a location, creating them if needed.
   *
   * @param node     The light to add.
   * @param location Where to add the light.
   */
  private def attach(node: LightNode, location: Location): Unit =
    val room = rooms.getOrElseUpdate(location.room, {
      val created = register(RoomNode(location.room))
      insert(rootItem.delegate, created)
      created
    })
    val container = location.group.fold[Container](room): id =>
      room.groups.getOrElseUpdate(id, {
        val created = register(GroupNode(location.room, id))
        insert(room.delegate, created)
        created
      })
    insert(container.delegate, node)
    container.lights(node.macAddress) = node

  /**
   * Removes a light's item from the room or group at a location, leaving any empty containers in place.
   *
   * @param node     The light to remove.
   * @param location Where the light currently is.
   */
  private def detach(node: LightNode, location: Location): Unit =
    val container = rooms.get(location.room).flatMap: room =>
      location.group.fold[Option[Container]](Some(room))(room.groups.get)
    container.foreach: found =>
      found.lights -= node.macAddress
      found.children -= node.delegate

  /**
   * Removes the group and room at a location if they no longer contain anything.
   *
   * @param location The location to prune.
   */
  private def prune(location: Location): Unit =
    rooms.get(location.room).foreach: room =>
      location.group.flatMap(room.groups.get).filter(_.lights.isEmpty).foreach: group =>
        room.groups -= group.group
        room.children -= group.delegate
        nodes -= group.delegate
      if room.groups.isEmpty && room.lights.isEmpty then
        rooms -= room.room
        rootItem.children -= room.delegate
        nodes -= room.delegate

  /**
   * A tree cell that renames its item when the label is double-clicked.
   *
   * Both the press and the release of the double click are consumed, because the cell's behavior acts on the press if
   * the item wasn't selected and on the release if it was.
   */
  private final class NameCell extends jfxsc.cell.TextFieldTreeCell[String](DefaultStringConverter()):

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

  /** How many pixels beyond either end of a label a double click still renames its item. */
  private val LabelSlack = 4.0

  /** The runs of digits and of other characters in a label. */
  private val Chunks = "\\d+|\\D+".r

  /** Orders labels ignoring case, comparing runs of digits by their numeric value. */
  private val NaturalOrdering: Ordering[String] = (left, right) =>
    val pairs = Chunks.findAllIn(left.toLowerCase).zipAll(Chunks.findAllIn(right.toLowerCase), "", "")
    pairs
      .map: (l, r) =>
        if l.nonEmpty && r.nonEmpty && l.head.isDigit && r.head.isDigit then BigInt(l).compare(BigInt(r))
        else l.compareTo(r)
      .find(_ != 0)
      .getOrElse(left.compareTo(right))

  /**
   * Where a light belongs in the tree.
   *
   * @param room  The room the light is in.
   * @param group The group within the room the light belongs to, if any.
   */
  private final case class Location(room: Room, group: Option[Group])

  /**
   * A tree item that can be renamed, and shows an emblem before its label.
   *
   * @param key          The key the name of this item is stored under.
   * @param defaultLabel The label of this item when it has no name.
   */
  private sealed abstract class Node(val key: String, val defaultLabel: String) extends TreeItem[String](defaultLabel):

    /** The emblem that shows what the lights of this item look like. */
    val emblem: Emblem = Emblem(EmblemSize)

    graphic = emblem

  /**
   * A tree item that contains lights, which starts expanded.
   *
   * @param key          The key the name of this item is stored under.
   * @param defaultLabel The label of this item when it has no name.
   */
  private sealed abstract class Container(key: String, defaultLabel: String) extends Node(key, defaultLabel):

    expanded = true

    /** The lights directly in this item, by MAC address. */
    val lights: mutable.Map[MacAddress, LightNode] = mutable.HashMap.empty

  /**
   * The tree item for a room, which lists its groups before its ungrouped lights.
   *
   * @param room The ID of the room.
   */
  private final class RoomNode(val room: Room) extends Container(s"room-$room", s"Room: $room"):

    /** The groups in this room, by ID. */
    val groups: mutable.Map[Group, GroupNode] = mutable.HashMap.empty

  /**
   * The tree item for a group within a room.
   *
   * @param room  The ID of the room the group is in.
   * @param group The ID of the group.
   */
  private final class GroupNode(room: Room, val group: Group) extends Container(s"group-$room-$group", s"Group: $group")

  /**
   * The tree item for a light, which is kept for as long as the view exists.
   *
   * @param initial The light when it was first seen.
   */
  private final class LightNode(initial: Light) extends Node(s"light-${initial.macAddress}", initial.macAddress):

    /** The MAC address of this light. */
    val macAddress: MacAddress = initial.macAddress

    /** The latest version of this light. */
    var light: Light = initial

    /** Where this light is in the tree, or none if it isn't shown. */
    var location: Option[Location] = None
