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

import scalafx.geometry.Pos
import scalafx.scene.Node
import scalafx.scene.control.{ToggleButton, ToggleGroup}
import scalafx.scene.layout.{HBox, Priority}

/**
 * A row of tab headers that share its width equally, exactly one of which is selected.
 *
 * The bar only selects tabs. The body of each tab is laid out elsewhere and attached with [[TabBar.body]], so a
 * container of bodies is only as tall as the selected one.
 *
 * @param tabs The tabs, in order. The first one is selected initially.
 */
final class TabBar(tabs: TabBar.Tab*) extends HBox:

  /** The group that keeps exactly one tab selected. */
  private val group = new ToggleGroup

  styleClass += "tab-bar"
  children = tabs
  tabs.foreach: tab =>
    tab.toggleGroup = group
    HBox.setHgrow(tab, Priority.Always)
  tabs.headOption.foreach(select)
  group.selectedToggle.onChange: (_, previous, current) =>
    if current == null && previous != null then group.selectToggle(previous)

  /**
   * Selects a tab.
   *
   * @param tab The tab to select.
   */
  def select(tab: TabBar.Tab): Unit =
    group.selectToggle(tab)

/**
 * Definitions associated with tab bars.
 */
object TabBar:

  /**
   * A tab header, with its heading centered.
   *
   * Its minimum and preferred widths are zero, so a bar that grows its tabs gives them all the same width, whatever
   * the lengths of their headings.
   *
   * @param heading The heading of the tab.
   */
  final class Tab(heading: String) extends ToggleButton(heading):
    minWidth = 0
    prefWidth = 0
    maxWidth = Double.MaxValue
    alignment = Pos.Center
    styleClass = Seq("tab-button")

  /**
   * Makes a node the body of a tab, which is only shown, and only takes part in layout, while the tab is selected.
   *
   * @param tab  The tab.
   * @param node The node the tab shows.
   * @return The node.
   */
  def body(tab: Tab, node: Node): Node =
    node.visible <== tab.selected
    node.managed <== node.visible
    node
