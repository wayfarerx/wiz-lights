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

import model.{Light, MacAddress}
import VirtualGroup.Member

/**
 * The names, virtual groups, light locations and appearance the user's settings hold, shared by the views that show and
 * change them.
 *
 * They are held as settings by key: names under the keys described by [[LightingView]], virtual groups as described
 * by [[VirtualGroup]], where each light was last seen as described by [[Placement]], and whether the application is
 * light or dark as described by [[Appearance]]. Every setting that changes is passed to `onChange` so it can be saved, and then every listener added with [[onChanged]] is called once, so
 * each view can show the change.
 *
 * This class is not thread-safe: it must only be used on the JavaFX application thread.
 *
 * @param initial  The settings to start with, by key.
 * @param onChange Called with the key of each setting that changes and its new value, or none if it was removed.
 */
private[ui] final class Preferences(initial: Map[String, String], onChange: (String, Option[String]) => Unit):

  /** The current settings, by key. */
  private val values = mutable.HashMap.from(initial)

  /** The virtual groups in the current settings, in order of their IDs. */
  private var groups = VirtualGroup.load(initial)

  /** The lights the current settings describe, with where each was last seen, if known. */
  private var lights = Placement.described(initial)

  /** The functions to call after the settings change. */
  private val listeners = mutable.ArrayBuffer.empty[() => Unit]

  /** The functions to call with the MAC addresses of lights that are about to be forgotten. */
  private val forgetters = mutable.ArrayBuffer.empty[Seq[MacAddress] => Unit]

  /**
   * Returns the name stored under a key.
   *
   * @param key The key of a room, group, light or virtual group.
   * @return The name stored under the key, if any.
   */
  def name(key: String): Option[String] = values.get(key)

  /** Returns whether the application is light or dark. */
  def appearance: Appearance = Appearance.from(values.get(Appearance.Key))

  /**
   * Changes whether the application is light or dark.
   *
   * @param chosen The new appearance.
   */
  def setAppearance(chosen: Appearance): Unit =
    change(Map(Appearance.Key -> chosen.setting))

  /** Returns every virtual group, in order of their IDs. */
  def virtualGroups: Seq[VirtualGroup] = groups

  /**
   * Returns a virtual group.
   *
   * @param id The ID of the virtual group.
   * @return The virtual group, if it exists.
   */
  def virtualGroup(id: Int): Option[VirtualGroup] = groups.find(_.id == id)

  /** Returns every light the settings describe, with where it was last seen, if known, by MAC address. */
  def describedLights: Map[MacAddress, Option[Placement]] = lights

  /**
   * Remembers where lights are, so they can be shown there before they are seen again.
   *
   * Only lights whose settings were reported are remembered, and a light that is in no room forgets where it was.
   *
   * @param seen The latest versions of lights.
   */
  def remember(seen: Iterable[Light]): Unit =
    val placements = seen.filter(_.info.isDefined).map: light =>
      Placement.key(light.macAddress) -> light.room.map(room => Placement.format(Placement(room, light.group)))
    change(placements.toMap)

  /**
   * Adds a function to call, on the JavaFX thread, after the settings change.
   *
   * @param listener The function to call.
   */
  def onChanged(listener: () => Unit): Unit =
    listeners += listener

  /**
   * Adds a function to call, on the JavaFX thread, with the MAC addresses of lights that are about to be forgotten,
   * before the functions added with [[onChanged]] are called.
   *
   * @param listener The function to call.
   */
  def onForgotten(listener: Seq[MacAddress] => Unit): Unit =
    forgetters += listener

  /**
   * Forgets lights: removes their names, where they were last seen, and their places in virtual groups. The functions
   * added with [[onForgotten]] are told first, so views can drop the lights, and then the functions added with
   * [[onChanged]] are called, even if no setting changed.
   *
   * @param macAddresses The MAC addresses of the lights to forget.
   */
  def forget(macAddresses: Seq[MacAddress]): Unit =
    val gone: Set[Member] = macAddresses.map(Member.LightMember(_)).toSet
    val lightChanges = macAddresses.flatMap: macAddress =>
      Seq(Member.LightMember(macAddress).key -> None, Placement.key(macAddress) -> None)
    val groupChanges = groups
      .filter(_.members.exists(gone))
      .flatMap(group => VirtualGroup.settings(group.copy(members = group.members.filterNot(gone))))
      .map((key, value) => key -> Some(value))
    val changes = lightChanges.toMap ++ groupChanges
    val changing = changes.exists((key, value) => values.get(key) != value)
    forgetters.foreach(_(macAddresses))
    change(changes)
    if !changing then listeners.foreach(_())

  /**
   * Gives a room, group, light or virtual group a name, or removes the name of anything but a virtual group, which
   * always has one.
   *
   * @param key  The key the name is stored under.
   * @param name The new name, or none to remove it.
   */
  def rename(key: String, name: Option[String]): Unit =
    if name.isDefined || !VirtualGroup.isNameKey(key) then change(Map(key -> name))

  /**
   * Creates a virtual group, named "New Group", or "New Group 2" and so on if that name is taken.
   *
   * @param members The rooms, groups and lights in the new virtual group.
   * @return The new virtual group.
   */
  def createGroup(members: Seq[Member]): VirtualGroup =
    val taken = groups.map(_.name).toSet
    val name = Iterator.from(1).map(n => if n == 1 then "New Group" else s"New Group $n").find(!taken(_)).get
    val group = VirtualGroup(groups.map(_.id).maxOption.fold(1)(_ + 1), name, members.distinct)
    store(group)
    group

  /**
   * Deletes virtual groups.
   *
   * @param ids The IDs of the virtual groups to delete.
   */
  def deleteGroups(ids: Iterable[Int]): Unit =
    change(ids.flatMap(id => Seq(VirtualGroup.nameKey(id) -> None, VirtualGroup.membersKey(id) -> None)).toMap)

  /**
   * Adds members to a virtual group, skipping any it already has.
   *
   * @param id      The ID of the virtual group.
   * @param members The members to add.
   */
  def addMembers(id: Int, members: Seq[Member]): Unit =
    updateMembers(id)(_ ++ members)

  /**
   * Removes members from a virtual group.
   *
   * @param id      The ID of the virtual group.
   * @param members The members to remove.
   */
  def removeMembers(id: Int, members: Seq[Member]): Unit =
    updateMembers(id)(_.filterNot(members.contains))

  /**
   * Replaces the members of a virtual group, keeping the order of the ones it already has and adding the rest after
   * them.
   *
   * @param id      The ID of the virtual group.
   * @param members The members the virtual group should have.
   */
  def setMembers(id: Int, members: Seq[Member]): Unit =
    updateMembers(id)(current => current.filter(members.contains) ++ members)

  /**
   * Changes the members of a virtual group, if it exists.
   *
   * @param id The ID of the virtual group.
   * @param f  Returns the new members from the current ones. Duplicates are removed from its result.
   */
  private def updateMembers(id: Int)(f: Seq[Member] => Seq[Member]): Unit =
    virtualGroup(id).foreach: group =>
      store(group.copy(members = f(group.members).distinct))

  /**
   * Stores a virtual group, replacing any with the same ID.
   *
   * @param group The virtual group to store.
   */
  private def store(group: VirtualGroup): Unit =
    change(VirtualGroup.settings(group).map((key, value) => key -> Some(value)))

  /**
   * Applies changes to the settings, then saves and announces the ones that differ from the current settings.
   *
   * @param changes The new value of each setting to change, or none to remove it, by key.
   */
  private def change(changes: Map[String, Option[String]]): Unit =
    val changed = changes.filter((key, value) => values.get(key) != value)
    if changed.nonEmpty then
      changed.foreach: (key, value) =>
        value match
          case Some(v) => values(key) = v
          case None => values -= key
        onChange(key, value)
      val current = values.toMap
      groups = VirtualGroup.load(current)
      lights = Placement.described(current)
      listeners.foreach(_())
