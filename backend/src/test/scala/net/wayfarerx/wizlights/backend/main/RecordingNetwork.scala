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

import java.net.InetAddress

import zio.{Chunk, Duration, Hub, Queue, Ref, Scope, UIO, URIO, ZIO}
import zio.stream.{UStream, ZStream}
import zio.test.TestClock

import model.*
import network.*
import protocol.*

/**
 * A network fake that records what is published and lets tests inject responses and topology events.
 *
 * @param published  The reference to the messages published so far, in order.
 * @param incoming   The hub that subscribers receive incoming messages from.
 * @param topology   The queue that the topology event stream is read from.
 * @param localhosts The reference to the local MAC and IP address that reaches each target.
 * @param failing    The reference to the flag that makes `publish` and `localhost` die.
 */
final class RecordingNetwork private(
  val published: Ref[Chunk[Outgoing]],
  incoming: Hub[Incoming],
  topology: Queue[Event],
  val localhosts: Ref[Map[InetAddress, (String, String)]],
  val failing: Ref[Boolean]
) extends Network:

  /* The stream of topology events offered by tests. */
  override def events: UStream[Event] = ZStream.fromQueue(topology)

  /* Return the local host configured for the target. */
  override def localhost(target: InetAddress): UIO[Option[(String, String)]] =
    failing.get.flatMap {
      case true => ZIO.dieMessage("localhost failed")
      case false => localhosts.get.map(_.get(target))
    }

  /* Record the message. */
  override def publish(message: Outgoing): UIO[Unit] =
    failing.get.flatMap {
      case true => ZIO.dieMessage("publish failed")
      case false => published.update(_ :+ message)
    }

  /* Subscribe to the messages offered by tests. */
  override def subscribe: URIO[Scope, UStream[Incoming]] = ZStream.fromHubScoped(incoming)

  /**
   * Delivers a response from a device to subscribers.
   *
   * @param address  The address of the device.
   * @param response The response.
   */
  def receive(address: InetAddress, response: Response): UIO[Unit] =
    incoming.publish(Incoming(address, response)).unit

  /**
   * Emits a topology event.
   *
   * @param event The topology event.
   */
  def emit(event: Event): UIO[Unit] = topology.offer(event).unit

  /** Returns and forgets the messages published so far. */
  def drain: UIO[Chunk[Outgoing]] = published.getAndSet(Chunk.empty)

  /** Returns the requests sent directly to the specified address so far. */
  def sentTo(address: InetAddress): UIO[Chunk[Request]] =
    published.get.map(_.collect { case Outgoing.Send(addresses, request) if addresses(address) => request })

  /** Returns the requests broadcast so far. */
  def broadcasts: UIO[Chunk[Request]] =
    published.get.map(_.collect { case Outgoing.Broadcast(request) => request })

/**
 * Factory and fixtures for the main package specs.
 */
object RecordingNetwork:

  /** Creates a recording network. */
  def make: UIO[RecordingNetwork] = for
    published <- Ref.make(Chunk.empty[Outgoing])
    incoming <- Hub.unbounded[Incoming]
    topology <- Queue.unbounded[Event]
    localhosts <- Ref.make(Map.empty[InetAddress, (String, String)])
    failing <- Ref.make(false)
  yield RecordingNetwork(published, incoming, topology, localhosts, failing)

  /** The MAC address of this controller. */
  val LocalMac = "0a0b0c0d0e0f"

  /** The IP address of this controller. */
  val LocalIp = "192.168.1.2"

  /** Returns a valid MAC address. */
  def mac(string: String): MacAddress = MacAddress.from(string).fold(sys.error, identity)

  /** Returns an IP address. */
  def ip(string: String): InetAddress = InetAddress.ofLiteral(string)

  /** Returns a valid brightness. */
  def brightness(value: Int): Brightness = Brightness.from(value).fold(sys.error, identity)

  /** Returns a valid temperature. */
  def temperature(value: Int): Temperature = Temperature.from(value).fold(sys.error, identity)

  /** Returns a valid speed. */
  def speed(value: Int): Speed = Speed.from(value).fold(sys.error, identity)

  /** Returns a valid color. */
  def color(r: Int, g: Int, b: Int, c: Int = 0, w: Int = 0): Color =
    Color.from(r, g, b, c, w).fold(errors => sys.error(errors.mkString), identity)

  /** Returns a valid source. */
  def source(string: String): Source = Source.from(string).fold(sys.error, identity)

  /** Returns an IP address model. */
  def ipAddress(string: String): IpAddress = IpAddress.from(string).fold(sys.error, identity)

  /** Returns a valid settings change. */
  def settings(macAddress: MacAddress, timestamp: Long): UIO[Changes.Settings] =
    Changes.Settings.make(macAddress, timestamp).orDie

  /** Returns a valid pilot change. */
  def pilot(macAddress: MacAddress, timestamp: Long, state: Boolean = true, src: Option[String] = None,
    pushed: Boolean = false, dimming: Option[Int] = None): UIO[Changes.Pilot] =
    Changes.Pilot.make(macAddress, timestamp, -50, state, dimming = dimming, src = src, pushed = pushed).orDie

  /** Lets the forked fibers run until they are all suspended, without moving the clock. */
  val settle: UIO[Unit] = TestClock.adjust(Duration.Zero)

  /** Moves the clock forward by the specified number of milliseconds. */
  def advance(millis: Long): UIO[Unit] = TestClock.adjust(Duration.fromMillis(millis))

  /** Returns the messages logged at warning level or above so far. */
  val warnings: UIO[Chunk[String]] =
    zio.test.ZTestLogger.logOutput.map(_.filter(_.logLevel >= zio.LogLevel.Warning).map(_.message()))

  /** Returns every message logged so far. */
  val logged: UIO[Chunk[String]] = zio.test.ZTestLogger.logOutput.map(_.map(_.message()))
