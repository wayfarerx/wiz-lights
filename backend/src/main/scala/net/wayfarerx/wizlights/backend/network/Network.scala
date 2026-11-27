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
package network

import java.net.{DatagramSocket, InetAddress, SocketException}

import scala.concurrent.duration.*

import io.netty.channel.nio.NioIoHandler
import io.netty.channel.MultiThreadIoEventLoopGroup

import zio.{Duration, Hub, IO, RIO, RLayer, Ref, Scope, UIO, URIO, ZIO, ZLayer}
import zio.stream.{SubscriptionRef, UStream, ZStream}

/**
 * A service that manages interaction with the network.
 */
trait Network:

  /** The stream of events describing changes to the local network topology. */
  def events: UStream[Event]

  /**
   * Returns the local MAC address and internet address for communicating with the specified target if available.
   *
   * @param target The destination address of the target device.
   * @return The local MAC address and internet address for the target if available.
   */
  def localhost(target: InetAddress): UIO[Option[(String, String)]]

  /**
   * Publishes a message to the command port.
   *
   * @param message The outgoing message to publish.
   */
  def publish(message: Outgoing): UIO[Unit]

  /**
   * Subscribes to responses received across all response ports.
   *
   * @return A subscription to incoming responses from all response ports.
   */
  def subscribe: URIO[Scope, UStream[Incoming]]

/**
 * The live implementation of the network service.
 *
 * @param topologyRef The cached local network topology.
 * @param socket      The socket to send outgoing messages from.
 * @param incomingHub The hub of incoming messages.
 * @param route       Returns the local IP address the operating system sends to a target from, if any.
 */
final class NetworkLive private[network](
  topologyRef: SubscriptionRef[Topology],
  socket: Socket,
  incomingHub: Hub[Incoming],
  route: InetAddress => UIO[Option[InetAddress]]
) extends Network:

  /* The stream of events describing changes to the local network topology. */
  override val events: UStream[Event] =
    topologyRef.changes.zipWithPrevious.mapConcat {
      case (Some(oldTopology), newTopology) => oldTopology.diff(newTopology)
      case _ => Nil
    }

  /*
   * Return the local MAC address and internet address for communicating with the specified target if available,
   * asking the operating system's routing table when the target is not on a local subnet.
   */
  override def localhost(target: InetAddress): UIO[Option[(String, String)]] =
    topologyRef.get.flatMap { topology =>
      topology.interfaceFor(target) match
        case Some(interface) => ZIO.some(interface.macAndIpAddresses)
        case None => route(target).map(_.flatMap(topology.interfaceAt).map(_.macAndIpAddresses))
    }

  /* Publish a command message to the command port. */
  override def publish(message: Outgoing): UIO[Unit] =
    topologyRef.get.flatMap(topology => socket(topology.destinations(message), message.request))

  /* Subscribe to responses received across all response ports. */
  override def subscribe: URIO[Scope, UStream[Incoming]] =
    ZStream.fromHubScoped(incomingHub)

/**
 * Factory for live network services.
 */
object NetworkLive:

  /** The layer that provides the default network service. */
  val layer: RLayer[Configuration, Network] = ZLayer.scoped {
    for
      config <- ZIO.service[Configuration]
      network <- make(
        config.incomingWindow,
        config.commandPort,
        config.listenerPort,
        config.refreshInterval
      )
    yield network
  }

  /**
   * Creates a live network representation.
   *
   * @param incomingWindow     The number of incoming responses to keep in the network hub.
   * @param commandPort        The network port devices receive commands on.
   * @param listenerPort       The network port to also listen on.
   * @param refreshInterval    The interval to wait between refreshing the local network topology.
   * @param discover           The effect that discovers the local network topology.
   * @param route              Returns the local IP address the operating system sends to a target from, if any.
   *                           Its answers are cached until the next topology refresh.
   * @return A live network representation.
   */
  def make(
    incomingWindow: Int,
    commandPort: Int,
    listenerPort: Int,
    refreshInterval: FiniteDuration,
    discover: IO[SocketException, Topology] = Topology.discover,
    route: InetAddress => UIO[Option[InetAddress]] = NetworkLive.route
  ): RIO[Scope, Network] =
    val refreshSleep = Duration.fromScala(refreshInterval)
    for
      eventLoopGroup <- ZIO.acquireRelease {
        ZIO.attemptBlocking(MultiThreadIoEventLoopGroup(NioIoHandler.newFactory))
      }(group => ZIO.attemptBlocking(group.close()).ignore)
      incomingHub <- Hub.sliding[Incoming](incomingWindow)
      socket <- Socket.make(commandPort, 0, eventLoopGroup, incomingHub)
      _ <- Socket.make(listenerPort, listenerPort, eventLoopGroup, incomingHub)
      topologyRef <- SubscriptionRef.make[Topology](Topology.Empty)
      routes <- Ref.make(Map.empty[InetAddress, Option[InetAddress]])
      _ <- refreshTopology(topologyRef, routes, discover)
      _ <- (ZIO.sleep(refreshSleep) *> refreshTopology(topologyRef, routes, discover)).forever.forkScoped
    yield NetworkLive(topologyRef, socket, incomingHub, cached(route, routes))

  /**
   * Returns the local IP address the operating system would send to a target from. Connecting a datagram socket
   * only consults the routing table, so nothing is sent.
   *
   * @param target The destination address of the target device.
   * @return The local IP address that reaches the target if there is a route to it.
   */
  def route(target: InetAddress): UIO[Option[InetAddress]] =
    ZIO.attemptBlocking {
      val socket = DatagramSocket()
      try
        socket.connect(target, RoutePort)
        Option(socket.getLocalAddress).filterNot(_.isAnyLocalAddress)
      finally socket.close()
    }.catchAllCause(ZIO.logDebugCause(s"Unable to find a route to $target.", _).as(None))

  /** The port that route lookups connect to, which is never sent to. */
  private val RoutePort = 9

  /**
   * Returns a route lookup that remembers its answers, including the absence of a route.
   *
   * @param route  The route lookup to cache.
   * @param routes The reference to the cached answers by target.
   * @return The caching route lookup.
   */
  private[network] def cached(
    route: InetAddress => UIO[Option[InetAddress]],
    routes: Ref[Map[InetAddress, Option[InetAddress]]]
  ): InetAddress => UIO[Option[InetAddress]] =
    target =>
      routes.get.flatMap {
        _.get(target) match
          case Some(local) => ZIO.succeed(local)
          case None => route(target).tap(local => routes.update(_.updated(target, local)))
      }

  /**
   * Refreshes the local network topology and forgets the cached routes, which may have changed with it.
   *
   * @param topologyRef The reference to the current local topology.
   * @param routes      The reference to the cached routes.
   * @param discover    The effect that discovers the local network topology.
   */
  private def refreshTopology(
    topologyRef: SubscriptionRef[Topology],
    routes: Ref[Map[InetAddress, Option[InetAddress]]],
    discover: IO[SocketException, Topology]
  ): UIO[Unit] =
    (discover.flatMap(topologyRef.set) *> routes.set(Map.empty)).catchAllCause {
      ZIO.logWarningCause("Failed to discover the local network topology.", _)
    }

