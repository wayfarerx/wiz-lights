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
package backend
package main

import java.util.concurrent.TimeUnit

import zio.{Clock, UIO}

/**
 * Extensions for the clock service.
 */
extension (clock: Clock)

  /** Returns the monotonic time of this clock in milliseconds. */
  private[main] def millis: UIO[Long] = clock.nanoTime.map(TimeUnit.NANOSECONDS.toMillis)
