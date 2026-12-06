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

import javafx.scene.control as jfxsc

import scalafx.Includes.*
import scalafx.beans.property.{ReadOnlyObjectProperty, ReadOnlyObjectWrapper}
import scalafx.scene.control.{TreeItem, TreeView}

import model.{Group, Light, MacAddress, Room}

/**
 * A tree view that shows the topology of the lights known to the application.
 *
 * The (hidden) root contains rooms, rooms contain groups followed by lights, and groups contain lights. Each level is
 * sorted by ID or MAC address. Rooms and groups are labeled "Room: " or "Group: " followed by their ID, and lights by
 * their MAC address. The view starts empty and only changes when [[update]] is called. Rooms and groups are created
 * when their first light arrives and removed when their last light leaves, so none are ever empty. A light whose room
 * or group changes keeps its tree item, which is moved to its new place. A light without a room isn't shown.
 *
 * The light whose item is selected is held in [[selectedLight]], which follows both the selection and updates to that
 * light. Moving items can disturb the selection, so the selected item is remembered before each move and selected
 * again afterward if it is still in the tree.
 *
 * This view is not thread-safe: like any other node, it must only be used on the JavaFX application thread.
 *
 * @param rootItem The hidden root of the tree.
 */
class LightingView private (rootItem: TreeItem[String]) extends TreeView[String](rootItem):

  import LightingView.*

  /** Creates an empty lighting view. */
  def this() = this(TreeItem[String]("Lighting"))

  showRoot = false
  rootItem.expanded = true

  /** The rooms that are shown, by ID. */
  private val rooms = mutable.TreeMap.empty[Room, RoomNode](using RoomOrdering)

  /** Every light that has been seen, shown or not, by MAC address. */
  private val lights = mutable.HashMap.empty[MacAddress, LightNode]

  /** Every light that has been seen, by the JavaFX tree item that shows it. */
  private val items = mutable.HashMap.empty[jfxsc.TreeItem[String], LightNode]

  /** The writable side of [[selectedLight]]. */
  private val selected = ReadOnlyObjectWrapper[Option[Light]](this, "selectedLight", None)

  /** The light whose item is selected, or none if nothing or a room or group is selected. */
  val selectedLight: ReadOnlyObjectProperty[Option[Light]] = selected.readOnlyProperty

  selectionModel().selectedItem.onChange((_, _, item) => selected.value = lightAt(item))

  /**
   * Places a light in the tree according to its room and group.
   *
   * @param light The light to place.
   */
  def update(light: Light): Unit =
    val node = lights.getOrElseUpdate(light.macAddress, {
      val created = LightNode(light)
      items(created.delegate) = created
      created
    })
    node.light = light
    val target = light.room.map(Location(_, light.group))
    if node.location != target then
      val remembered = Option(selectionModel().getSelectedItem)
      val previous = node.location
      previous.foreach(detach(node, _))
      target.foreach(attach(node, _))
      node.location = target
      previous.foreach(prune)
      restore(remembered)
    selected.value = lightAt(selectionModel().getSelectedItem)

  /**
   * Returns the light shown by a tree item.
   *
   * @param item The tree item, which may be null.
   * @return The light shown by the item, or none if it is null or isn't a light.
   */
  private def lightAt(item: jfxsc.TreeItem[String]): Option[Light] =
    Option(item).flatMap(items.get).map(_.light)

  /**
   * Selects an item again after the tree has changed, or clears the selection if the item is no longer in the tree.
   *
   * @param remembered The item that was selected before the change, if any.
   */
  private def restore(remembered: Option[jfxsc.TreeItem[String]]): Unit =
    val selection = selectionModel()
    remembered.filter(isInTree) match
      case Some(item) => if selection.getSelectedItem ne item then selection.select(item)
      case None => selection.clearSelection()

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
    val room = rooms.getOrElse(location.room, {
      val created = RoomNode(location.room)
      rootItem.children.insert(rooms.rangeUntil(location.room).size, created.delegate)
      rooms(location.room) = created
      created
    })
    location.group match
      case Some(id) =>
        val group = room.groups.getOrElse(id, {
          val created = GroupNode(id)
          room.children.insert(room.groups.rangeUntil(id).size, created.delegate)
          room.groups(id) = created
          created
        })
        group.children.insert(group.lights.rangeUntil(node.macAddress).size, node.delegate)
        group.lights(node.macAddress) = node
      case None =>
        room.children.insert(room.groups.size + room.lights.rangeUntil(node.macAddress).size, node.delegate)
        room.lights(node.macAddress) = node

  /**
   * Removes a light's item from the room or group at a location, leaving any empty containers in place.
   *
   * @param node     The light to remove.
   * @param location Where the light currently is.
   */
  private def detach(node: LightNode, location: Location): Unit =
    rooms.get(location.room).foreach: room =>
      location.group match
        case Some(id) =>
          room.groups.get(id).foreach: group =>
            group.lights -= node.macAddress
            group.children -= node.delegate
        case None =>
          room.lights -= node.macAddress
          room.children -= node.delegate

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
      if room.groups.isEmpty && room.lights.isEmpty then
        rooms -= room.room
        rootItem.children -= room.delegate

/**
 * Definitions associated with lighting views.
 */
object LightingView:

  /** The ordering of room IDs. */
  private val RoomOrdering: Ordering[Room] = Ordering.Int.on[Room](identity)

  /** The ordering of group IDs. */
  private val GroupOrdering: Ordering[Group] = Ordering.Int.on[Group](identity)

  /** The ordering of MAC addresses. */
  private val MacAddressOrdering: Ordering[MacAddress] = Ordering.String.on[MacAddress](identity)

  /**
   * Where a light belongs in the tree.
   *
   * @param room  The room the light is in.
   * @param group The group within the room the light belongs to, if any.
   */
  private final case class Location(room: Room, group: Option[Group])

  /**
   * The tree item for a room, which lists its groups before its ungrouped lights.
   *
   * @param room The ID of the room.
   */
  private final class RoomNode(val room: Room) extends TreeItem[String](s"Room: $room"):

    expanded = true

    /** The groups in this room, by ID. */
    val groups: mutable.TreeMap[Group, GroupNode] = mutable.TreeMap.empty(using GroupOrdering)

    /** The lights directly in this room, by MAC address. */
    val lights: mutable.TreeMap[MacAddress, LightNode] = mutable.TreeMap.empty(using MacAddressOrdering)

  /**
   * The tree item for a group within a room.
   *
   * @param group The ID of the group.
   */
  private final class GroupNode(val group: Group) extends TreeItem[String](s"Group: $group"):

    expanded = true

    /** The lights in this group, by MAC address. */
    val lights: mutable.TreeMap[MacAddress, LightNode] = mutable.TreeMap.empty(using MacAddressOrdering)

  /**
   * The tree item for a light, which is kept for as long as the view exists.
   *
   * @param initial The light when it was first seen.
   */
  private final class LightNode(initial: Light) extends TreeItem[String](initial.macAddress):

    /** The MAC address of this light. */
    val macAddress: MacAddress = initial.macAddress

    /** The latest version of this light. */
    var light: Light = initial

    /** Where this light is in the tree, or none if it isn't shown. */
    var location: Option[Location] = None
