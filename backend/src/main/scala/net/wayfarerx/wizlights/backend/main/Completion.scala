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

import model.*

/**
 * How an incoming response relates to the requests that are in flight.
 */
private enum Completion:

  /**
   * The response answers a request that was still in flight.
   *
   * @param id       The correlation ID of the request.
   * @param updates  The updates the request carried, in the order they were made, if any.
   * @param issuedAt The time the request was issued.
   */
  case Answered(id: Int, updates: List[Update], issuedAt: Long)

  /** The response has no correlation ID, so it was pushed by the device or answers a broadcast. */
  case Unsolicited

  /** The response answers a request that has since been completed, canceled or expired. */
  case Stale
