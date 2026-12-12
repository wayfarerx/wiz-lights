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

import java.nio.file.{Path, Paths}

/**
 * The operating system the application runs on, and where it keeps the user's files there.
 */
private[app] object OperatingSystem:

  /** True if the application is running on macOS. */
  def isMacOS: Boolean = name.startsWith("Mac")

  /** True if the application is running on Windows. */
  def isWindows: Boolean = name.startsWith("Windows")

  /** The user's home directory. */
  def home: Path = Paths.get(java.lang.System.getProperty("user.home"))

  /**
   * The Windows directory for the user's application data that roams with their account: `%APPDATA%`, or
   * `AppData\Roaming` in their home directory if it isn't set.
   */
  def roamingAppData: Path = fromEnvironment("APPDATA", "Roaming")

  /**
   * The Windows directory for the user's application data that stays on this computer: `%LOCALAPPDATA%`, or
   * `AppData\Local` in their home directory if it isn't set.
   */
  def localAppData: Path = fromEnvironment("LOCALAPPDATA", "Local")

  /** The name of the operating system. */
  private def name: String = java.lang.System.getProperty("os.name", "")

  /**
   * A directory named by an environment variable, or a directory under `AppData` in the user's home directory if the
   * variable isn't set.
   *
   * @param variable The environment variable that names the directory.
   * @param fallback The directory under `AppData` to use if the variable isn't set.
   * @return The directory.
   */
  private def fromEnvironment(variable: String, fallback: String): Path =
    Option(java.lang.System.getenv(variable)).filter(_.nonEmpty).map(Paths.get(_))
      .getOrElse(home.resolve("AppData").resolve(fallback))
