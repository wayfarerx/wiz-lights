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

/**
 * A tree view that shows the topology of the lights known to the application.
 *
 * The (hidden) root contains rooms followed by lights that belong in no room, rooms contain groups followed by lights,
 * and groups contain lights. Rooms and groups appear when their first light arrives and disappear when their last
 * light leaves, so none are ever empty. Lights the settings describe are shown where they were last seen, or after
 * the rooms if that isn't known, until they are seen. A light whose room or group changes keeps its tree item, which is
 * moved to its new place. A light without a room is only shown if the settings describe it.
 *
 * Right-clicking the selection offers to add it to a virtual group, or to a new one, to rename it if it is a single
 * item, and to forget the unavailable lights in it. Otherwise, it behaves as described by [[LightingView]].
 *
 * @param preferences The names and virtual groups to show.
 * @param onCreated   Called with the ID of a virtual group created from this view's menu, so it can be revealed.
 */
private[ui] final class DevicesView(preferences: Preferences, onCreated: Int => Unit)
  extends LightingView(preferences, onCreated):

  import LightingView.*

  refresh()

  /* Lay out the lights by room and group. */
  override protected def layout: Seq[Entry] =
    topology(placed)

  /* Offer to add the selection to a virtual group, rename a single item, and forget unavailable lights. */
  override protected def menuItems: Seq[jfxsc.MenuItem] =
    sections(addToGroupItems(selectedNodes.flatMap(_.member).distinct), renameItems, forgetItems)
