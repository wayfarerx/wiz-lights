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
import javafx.scene.input.{KeyCode, KeyEvent}

import scalafx.beans.property.{ReadOnlyBooleanProperty, ReadOnlyBooleanWrapper}

import model.Light
import VirtualGroup.Member

/**
 * A tree view that shows the user's virtual groups and lets the user change them.
 *
 * The (hidden) root contains the virtual groups, and each virtual group contains its members: rooms, groups and
 * lights. A room or group member is laid out like the same room or group on the Devices tab, holding whichever lights
 * are in it now or were last seen in it. A member is shown even while it holds no lights, so it can still be removed.
 * The same light can appear more than once, in different virtual groups or in one, and each of its items follows it.
 *
 * Right-clicking the selection offers to create a virtual group, edit the members of the virtual group the selection
 * is in, add the selection to a virtual group, remove the selected members from their virtual groups, delete the
 * selected virtual groups, rename a single item, and forget the selected unavailable lights. Pressing delete or
 * backspace removes the selected members and, once the user confirms it, deletes the selected virtual groups.
 * Otherwise, it behaves as described by [[LightingView]].
 *
 * @param preferences The names and virtual groups to show and change.
 * @param onCreated   Called with the ID of each virtual group created from this view, so it can be revealed.
 */
private[ui] final class GroupsView(preferences: Preferences, onCreated: Int => Unit)
  extends LightingView(preferences, onCreated):

  import GroupsView.*
  import LightingView.*

  /** The writable side of [[canRemove]]. */
  private val removable = new ReadOnlyBooleanWrapper(this, "canRemove", false)

  /** True if the selection includes members or virtual groups that [[removeSelected]] would remove. */
  val canRemove: ReadOnlyBooleanProperty = removable.readOnlyProperty

  /** The writable side of [[canEditMembers]]. */
  private val membersEditable = new ReadOnlyBooleanWrapper(this, "canEditMembers", false)

  /** True if the selection is all in one virtual group, whose members [[editMembers]] would edit. */
  val canEditMembers: ReadOnlyBooleanProperty = membersEditable.readOnlyProperty

  /** The writable side of [[hasGroups]]. */
  private val populated = new ReadOnlyBooleanWrapper(this, "hasGroups", false)

  /** True if there are any virtual groups. */
  val hasGroups: ReadOnlyBooleanProperty = populated.readOnlyProperty

  refresh()

  /** Creates an empty virtual group and reveals it so it can be renamed. */
  def createEmptyGroup(): Unit =
    createGroup(Seq.empty)

  /**
   * Removes the selected members from their virtual groups and deletes the selected virtual groups, but only if the
   * user confirms the deletion when there are virtual groups to delete.
   */
  def removeSelected(): Unit =
    val groups = selectedGroups
    if groups.isEmpty || confirmDelete(groups) then
      selectedMemberships
        .filterNot((id, _) => groups.contains(id))
        .groupMap(_._1)(_._2)
        .foreach((id, members) => preferences.removeMembers(id, members))
      if groups.nonEmpty then preferences.deleteGroups(groups)

  /** Removes the selected members from their virtual groups. */
  private[ui] def removeSelectedMembers(): Unit =
    selectedMemberships
      .groupMap(_._1)(_._2)
      .foreach((id, members) => preferences.removeMembers(id, members))

  /** Deletes the selected virtual groups, if any, once the user confirms it. */
  private[ui] def deleteSelectedGroups(): Unit =
    val groups = selectedGroups
    if groups.nonEmpty && confirmDelete(groups) then preferences.deleteGroups(groups)

  /** Lets the user choose the members of the virtual group the selection is in, if it is all in one. */
  def editMembers(): Unit =
    contextGroup.flatMap(preferences.virtualGroup).foreach: group =>
      MembersDialog.show(window, group, placed, labelOf).foreach(preferences.setMembers(group.id, _))

  /* Lay out the virtual groups and their members. */
  override protected def layout: Seq[Entry] =
    preferences.virtualGroups.map: group =>
      val prefix = s"${VirtualGroup.nameKey(group.id)}/"
      Entry(VirtualGroup.nameKey(group.id), Kind.Virtual(group.id), None, group.members.map(memberEntry(prefix, _)))

  /* Offer to create, edit, fill, empty, delete and rename. */
  override protected def menuItems: Seq[jfxsc.MenuItem] =
    val memberships = selectedMemberships
    val groups = selectedGroups
    sections(
      Seq(menuItem("New Group", createEmptyGroup())) ++
        Option.when(contextGroup.isDefined)(menuItem("Edit Members…", editMembers())),
      addToGroupItems(selectedNodes.flatMap(_.member).distinct),
      renameItems,
      Option.when(memberships.nonEmpty)(menuItem("Remove from Group", removeSelected())).toSeq ++
        Option.when(groups.nonEmpty):
          menuItem(deleteLabel(groups.size), removeSelected()),
      forgetItems
    )

  /* Remove the selection when delete or backspace is pressed. */
  override protected def keyPressed(event: KeyEvent): Unit =
    if event.getCode == KeyCode.DELETE || event.getCode == KeyCode.BACK_SPACE then
      event.consume()
      removeSelected()

  /* Update the state of the actions. */
  override protected def refreshed(): Unit =
    removable.value = selectedGroups.nonEmpty || selectedMemberships.nonEmpty
    membersEditable.value = contextGroup.isDefined
    populated.value = preferences.virtualGroups.nonEmpty

  /**
   * Lays out a member of a virtual group.
   *
   * @param prefix The prefix of the IDs of the member's entries, which is unique to its virtual group.
   * @param member The member to lay out.
   * @return The member's entry.
   */
  private def memberEntry(prefix: String, member: Member): Entry =
    val inside = s"$prefix${member.key}/"
    val all = placed
    member match
      case Member.RoomMember(room) => roomEntry(inside, room, all.filter(_.placement.exists(_.room == room)))
      case Member.GroupMember(room, group) =>
        val inGroup = all.filter(_.placement.contains(Placement(room, Some(group))))
        groupEntry(inside, room, group, inGroup.map(_.light))
      case Member.LightMember(macAddress) =>
        lightEntry(inside, lights.getOrElse(macAddress, Light(macAddress, None, None)))

  /** The IDs of the selected virtual groups. */
  private[ui] def selectedGroups: Seq[Int] =
    selectedNodes.flatMap(_.virtualGroup)

  /** The selected members of virtual groups, with the IDs of the virtual groups they are in. */
  private[ui] def selectedMemberships: Seq[(Int, Member)] =
    selectedNodes.flatMap(node => node.owner.zip(node.member))

  /** The ID of the virtual group that every selected item is or is in, if there is a selection and only one. */
  private def contextGroup: Option[Int] =
    selectedNodes.flatMap(_.enclosingGroup).distinct match
      case Seq(id) if selectedNodes.forall(_.enclosingGroup.isDefined) => Some(id)
      case _ => None

  /**
   * Asks the user to confirm deleting virtual groups.
   *
   * @param ids The IDs of the virtual groups to delete.
   * @return True if the user confirmed.
   */
  private def confirmDelete(ids: Seq[Int]): Boolean =
    val names = ids.flatMap(preferences.virtualGroup).map(_.name)
    val one = names.sizeIs == 1
    confirm(
      window,
      if one then "Delete Group" else "Delete Groups",
      if one then s"Delete the group \u201c${names.head}\u201d?" else s"Delete ${names.size} groups?",
      s"The rooms, groups and lights in ${if one then "it" else "them"} aren't changed.",
      "Delete"
    )

/**
 * Definitions associated with groups views.
 */
private[ui] object GroupsView:

  /**
   * Returns the label of the action that deletes virtual groups.
   *
   * @param count How many virtual groups it deletes.
   * @return The label of the action.
   */
  def deleteLabel(count: Int): String =
    if count == 1 then "Delete Group…" else s"Delete $count Groups…"
