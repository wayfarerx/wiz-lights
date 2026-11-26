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

import java.net.InetAddress

import scala.concurrent.duration.*

import zio.{IO, ZIO}

/**
 * The configuration properties for the backend.
 *
 * @param incomingWindow    The number of incoming responses to keep in the network hub.
 * @param commandPort       The network port to send commands on.
 * @param listenerPort      The network port to also listen on.
 * @param discoveryInterval The frequency of broadcast discovery attempts.
 * @param refreshInterval   The frequency of local network topology refreshes.
 * @param registrationTtl   The duration after which a bulb registration is refreshed.
 * @param purgeTimeout      The timeout for devices that do not respond.
 * @param settingsMaxAge    The age after which device settings are read again.
 * @param coalesceWindow    The minimum time between updates sent to the same device.
 * @param burstPacing       The delay between consecutive requests when one request goes to many devices.
 * @param invocationTimeout The time after which an outgoing request is considered abandoned.
 * @param guardHeadroom     The extra time optimistic state stays guarded after the last attempt is due an answer.
 * @param responseTimeout   The time to wait for an answer after the only attempt when there are no retry backoffs.
 * @param retryBackoffs     The durations to wait between retrying outgoing messages.
 * @param knownDevices      The known device addresses for discovering lights across subnets.
 */
case class Configuration private(
  incomingWindow: Int,
  commandPort: Int,
  listenerPort: Int,
  discoveryInterval: FiniteDuration,
  refreshInterval: FiniteDuration,
  registrationTtl: FiniteDuration,
  purgeTimeout: FiniteDuration,
  settingsMaxAge: FiniteDuration,
  coalesceWindow: FiniteDuration,
  burstPacing: FiniteDuration,
  invocationTimeout: FiniteDuration,
  guardHeadroom: FiniteDuration,
  responseTimeout: FiniteDuration,
  retryBackoffs: List[FiniteDuration],
  knownDevices: Set[InetAddress]
)

/**
 * Factory for backend configurations.
 */
object Configuration:

  /** The default number of incoming responses to keep in the network hub. */
  val DefaultIncomingWindow: Int = 512

  /** The default network port to send commands on. */
  val DefaultCommandPort: Int = 38899

  /** The default network port to listen on. */
  val DefaultListenerPort: Int = 38900

  /** The default frequency of broadcast discovery attempts. */
  val DefaultDiscoveryInterval: FiniteDuration = 25.seconds

  /** The default frequency of local network topology refreshes. */
  val DefaultRefreshInterval: FiniteDuration = 40.seconds

  /** The default duration after which a bulb registration is refreshed. */
  val DefaultRegistrationTtl: FiniteDuration = 5.minutes

  /** The default timeout for devices that do not respond. */
  val DefaultPurgeTimeout: FiniteDuration = 3.minutes

  /** The default age after which device settings are read again. */
  val DefaultSettingsMaxAge: FiniteDuration = 1.hour

  /** The default minimum time between updates sent to the same device. */
  val DefaultCoalesceWindow: FiniteDuration = 50.milliseconds

  /** The default delay between consecutive requests when one request goes to many devices. */
  val DefaultBurstPacing: FiniteDuration = 5.milliseconds

  /** The default time after which an outgoing request is considered abandoned. */
  val DefaultInvocationTimeout: FiniteDuration = 30.seconds

  /** The default extra time optimistic state stays guarded after the last attempt is due an answer. */
  val DefaultGuardHeadroom: FiniteDuration = 500.milliseconds

  /** The default time to wait for an answer after the only attempt when there are no retry backoffs. */
  val DefaultResponseTimeout: FiniteDuration = 500.milliseconds

  /** The default durations to wait between retrying outgoing messages. */
  val DefaultRetryBackoffs: List[FiniteDuration] = 200.milliseconds :: 350.milliseconds :: 500.milliseconds :: Nil

  /** The default known device addresses for discovering lights across subnets. */
  val DefaultKnownDevices: Set[InetAddress] = Set.empty

  /**
   * Creates a new backend configuration.
   *
   * @param incomingWindow    The number of incoming responses to keep in the network hub.
   * @param commandPort       The network port to send commands on.
   * @param listenerPort      The network port to listen on.
   * @param discoveryInterval The frequency of broadcast discovery attempts.
   * @param refreshInterval   The frequency of local network topology refreshes.
   * @param purgeTimeout      The timeout for devices that do not respond.
   * @param settingsMaxAge    The age after which device settings are read again.
   * @param coalesceWindow    The minimum time between updates sent to the same device.
   * @param burstPacing       The delay between consecutive requests when one request goes to many devices.
   * @param invocationTimeout The time after which an outgoing request is considered abandoned.
   * @param guardHeadroom     The extra time optimistic state stays guarded after the last attempt is due an answer.
   * @param responseTimeout   The time to wait for an answer after the only attempt when there are no retry backoffs.
   * @param retryBackoffs     The durations to wait between retrying outgoing messages.
   * @param registrationTtl   The duration after which a bulb registration is refreshed.
   * @param knownDevices      The known device addresses for discovering lights across subnets.
   * @return A new backend configuration.
   */
  def make(
    incomingWindow: Int = DefaultIncomingWindow,
    commandPort: Int = DefaultCommandPort,
    listenerPort: Int = DefaultListenerPort,
    discoveryInterval: FiniteDuration = DefaultDiscoveryInterval,
    refreshInterval: FiniteDuration = DefaultRefreshInterval,
    registrationTtl: FiniteDuration = DefaultRegistrationTtl,
    purgeTimeout: FiniteDuration = DefaultPurgeTimeout,
    settingsMaxAge: FiniteDuration = DefaultSettingsMaxAge,
    coalesceWindow: FiniteDuration = DefaultCoalesceWindow,
    burstPacing: FiniteDuration = DefaultBurstPacing,
    invocationTimeout: FiniteDuration = DefaultInvocationTimeout,
    guardHeadroom: FiniteDuration = DefaultGuardHeadroom,
    responseTimeout: FiniteDuration = DefaultResponseTimeout,
    retryBackoffs: Iterable[FiniteDuration] = DefaultRetryBackoffs,
    knownDevices: Iterable[InetAddress] = DefaultKnownDevices
  ): IO[IllegalArgumentException, Configuration] =
    validNetworkPort(commandPort) validate
      validNetworkPort(listenerPort) validate
      validDiscoveryInterval(discoveryInterval) validate
      validRefreshInterval(refreshInterval) validate
      validRegistrationTtl(registrationTtl)  validate
      validPurgeTimeout(purgeTimeout) validate
      validSettingsMaxAge(settingsMaxAge) validate
      validCoalesceWindow(coalesceWindow) validate
      validBurstPacing(burstPacing) validate
      validInvocationTimeout(invocationTimeout) validate
      validGuardHeadroom(guardHeadroom) validate
      validResponseTimeout(responseTimeout) validate
      validRetryBackoffs(retryBackoffs)map { _ =>
      Configuration(
        incomingWindow,
        commandPort,
        listenerPort,
        discoveryInterval,
        refreshInterval,
        registrationTtl,
        purgeTimeout,
        settingsMaxAge,
        coalesceWindow,
        burstPacing,
        invocationTimeout,
        guardHeadroom,
        responseTimeout,
        retryBackoffs.toList,
        knownDevices.toSet
      )
    }

  /**
   * Validates that the network port is a valid IP port.
   *
   * @param networkPort The network port to validate.
   */
  private def validNetworkPort(networkPort: Int): IO[IllegalArgumentException, Unit] =
    ZIO.fail(IllegalArgumentException(s"Invalid network port: $networkPort."))
      .unless(networkPort >= 1 && networkPort <= 65535).unit

  /**
   * Validates that the discovery interval is a positive duration.
   *
   * @param discoveryInterval The discovery interval to validate.
   */
  private def validDiscoveryInterval(discoveryInterval: FiniteDuration): IO[IllegalArgumentException, Unit] =
    ZIO.fail(IllegalArgumentException(s"Invalid discovery interval: $discoveryInterval."))
      .unless(discoveryInterval > Duration.Zero).unit

  /**
   * Validates that the refresh interval is a positive duration.
   *
   * @param refreshInterval The refresh interval to validate.
   */
  private def validRefreshInterval(refreshInterval: FiniteDuration): IO[IllegalArgumentException, Unit] =
    ZIO.fail(IllegalArgumentException(s"Invalid refresh interval: $refreshInterval."))
      .unless(refreshInterval > Duration.Zero).unit

  /**
   * Validates that the registration TTL is a positive duration.
   *
   * @param registrationTtl The registration TTL to validate.
   */
  private def validRegistrationTtl(registrationTtl: FiniteDuration): IO[IllegalArgumentException, Unit] =
    ZIO.fail(IllegalArgumentException(s"Invalid registration TTL: $registrationTtl."))
      .unless(registrationTtl > Duration.Zero).unit

  /**
   * Validates that the purge timeout is a positive duration.
   *
   * @param purgeTimeout The purge timeout to validate.
   */
  private def validPurgeTimeout(purgeTimeout: FiniteDuration): IO[IllegalArgumentException, Unit] =
    ZIO.fail(IllegalArgumentException(s"Invalid purge timeout: $purgeTimeout."))
      .unless(purgeTimeout > Duration.Zero).unit

  /**
   * Validates that the settings max age is a positive duration.
   *
   * @param settingsMaxAge The settings max age to validate.
   */
  private def validSettingsMaxAge(settingsMaxAge: FiniteDuration): IO[IllegalArgumentException, Unit] =
    ZIO.fail(IllegalArgumentException(s"Invalid settings max age: $settingsMaxAge."))
      .unless(settingsMaxAge > Duration.Zero).unit

  /**
   * Validates that the coalesce window is a non-negative duration.
   *
   * @param coalesceWindow The coalesce window to validate.
   */
  private def validCoalesceWindow(coalesceWindow: FiniteDuration): IO[IllegalArgumentException, Unit] =
    ZIO.fail(IllegalArgumentException(s"Invalid coalesce window: $coalesceWindow."))
      .unless(coalesceWindow >= Duration.Zero).unit

  /**
   * Validates that the burst pacing is a non-negative duration.
   *
   * @param burstPacing The burst pacing to validate.
   */
  private def validBurstPacing(burstPacing: FiniteDuration): IO[IllegalArgumentException, Unit] =
    ZIO.fail(IllegalArgumentException(s"Invalid burst pacing: $burstPacing."))
      .unless(burstPacing >= Duration.Zero).unit

  /**
   * Validates that the invocation timeout is a positive duration.
   *
   * @param invocationTimeout The invocation timeout to validate.
   */
  private def validInvocationTimeout(invocationTimeout: FiniteDuration): IO[IllegalArgumentException, Unit] =
    ZIO.fail(IllegalArgumentException(s"Invalid invocation timeout: $invocationTimeout."))
      .unless(invocationTimeout > Duration.Zero).unit

  /**
   * Validates that the guard headroom is a non-negative duration.
   *
   * @param guardHeadroom The guard headroom to validate.
   */
  private def validGuardHeadroom(guardHeadroom: FiniteDuration): IO[IllegalArgumentException, Unit] =
    ZIO.fail(IllegalArgumentException(s"Invalid guard headroom: $guardHeadroom."))
      .unless(guardHeadroom >= Duration.Zero).unit

  /**
   * Validates that the response timeout is a positive duration.
   *
   * @param responseTimeout The response timeout to validate.
   */
  private def validResponseTimeout(responseTimeout: FiniteDuration): IO[IllegalArgumentException, Unit] =
    ZIO.fail(IllegalArgumentException(s"Invalid response timeout: $responseTimeout."))
      .unless(responseTimeout > Duration.Zero).unit

  /**
   * Validates that the retry backoffs are all positive durations.
   *
   * @param retryBackoffs The retry backoffs to validate.
   */
  private def validRetryBackoffs(retryBackoffs: Iterable[FiniteDuration]): IO[IllegalArgumentException, Unit] =
    retryBackoffs.foldLeft[IO[IllegalArgumentException, Unit]](ZIO.unit)((u, r) => u validate validRetryBackoff(r))

  /**
   * Validates that a retry backoff is a positive duration.
   *
   * @param retryBackoff The retry backoff to validate.
   */
  private def validRetryBackoff(retryBackoff: FiniteDuration): IO[IllegalArgumentException, Unit] =
    ZIO.fail(IllegalArgumentException(s"Invalid retry backoff: $retryBackoff."))
      .unless(retryBackoff > Duration.Zero).unit
