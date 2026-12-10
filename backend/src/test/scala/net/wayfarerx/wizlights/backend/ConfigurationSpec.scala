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

import zio.Scope
import zio.test.*
import zio.test.Assertion.*

/**
 * Specifications for backend Configuration.
 */
object ConfigurationSpec extends ZIOSpecDefault:

  private val negativeSecond = 0.seconds - 1.second
  private val negativeMillisecond = 0.milliseconds - 1.milliseconds
  private val negativeFiveMilliseconds = 0.milliseconds - 5.milliseconds

  override def spec: Spec[TestEnvironment & Scope, Any] = suite("ConfigurationSpec")(
    test("create default configuration with make") {
      for
        config <- Configuration.make()
      yield assertTrue(
        config.incomingWindow == Configuration.DefaultIncomingWindow,
        config.commandPort == Configuration.DefaultCommandPort,
        config.listenerPort == Configuration.DefaultListenerPort,
        config.discoveryInterval == Configuration.DefaultDiscoveryInterval,
        config.refreshInterval == Configuration.DefaultRefreshInterval,
        config.registrationTtl == Configuration.DefaultRegistrationTtl,
        config.pushTimeout == Configuration.DefaultPushTimeout,
        config.silenceTimeout == Configuration.DefaultSilenceTimeout,
        config.purgeTimeout == Configuration.DefaultPurgeTimeout,
        config.settingsMaxAge == Configuration.DefaultSettingsMaxAge,
        config.coalesceWindow == Configuration.DefaultCoalesceWindow,
        config.burstPacing == Configuration.DefaultBurstPacing,
        config.invocationTimeout == Configuration.DefaultInvocationTimeout,
        config.guardHeadroom == Configuration.DefaultGuardHeadroom,
        config.responseTimeout == Configuration.DefaultResponseTimeout,
        config.inactivityFactor == Configuration.DefaultInactivityFactor,
        config.purgeFactor == Configuration.DefaultPurgeFactor,
        config.topologyDebounce == Configuration.DefaultTopologyDebounce,
        config.renewalFraction == Configuration.DefaultRenewalFraction,
        config.announceBackoffs == Configuration.DefaultAnnounceBackoffs,
        config.retryBackoffs == Configuration.DefaultRetryBackoffs,
        config.knownDevices == Configuration.DefaultKnownDevices
      )
    },
    test("create custom configuration with make") {
      val customDevices = List(
        InetAddress.getByName("192.168.1.10"),
        InetAddress.getByName("192.168.1.20")
      )
      val customBackoffs = List(100.milliseconds, 250.milliseconds)
      val customAnnouncements = List(2.seconds, 5.seconds)
      for
        config <- Configuration.make(
          incomingWindow = 1000,
          commandPort = 12345,
          listenerPort = 12346,
          discoveryInterval = 10.seconds,
          refreshInterval = 15.seconds,
          registrationTtl = 2.minutes,
          pushTimeout = 45.seconds,
          silenceTimeout = 12.seconds,
          purgeTimeout = 1.minute,
          settingsMaxAge = 30.minutes,
          coalesceWindow = 75.milliseconds,
          burstPacing = 10.milliseconds,
          invocationTimeout = 45.seconds,
          guardHeadroom = 250.milliseconds,
          responseTimeout = 750.milliseconds,
          inactivityFactor = 3.0,
          purgeFactor = 4.0,
          topologyDebounce = 1.second,
          renewalFraction = 0.4,
          announceBackoffs = customAnnouncements,
          retryBackoffs = customBackoffs,
          knownDevices = customDevices
        )
      yield assertTrue(
        config.incomingWindow == 1000,
        config.commandPort == 12345,
        config.listenerPort == 12346,
        config.discoveryInterval == 10.seconds,
        config.refreshInterval == 15.seconds,
        config.registrationTtl == 2.minutes,
        config.pushTimeout == 45.seconds,
        config.silenceTimeout == 12.seconds,
        config.purgeTimeout == 1.minute,
        config.settingsMaxAge == 30.minutes,
        config.coalesceWindow == 75.milliseconds,
        config.burstPacing == 10.milliseconds,
        config.invocationTimeout == 45.seconds,
        config.guardHeadroom == 250.milliseconds,
        config.responseTimeout == 750.milliseconds,
        config.inactivityFactor == 3.0,
        config.purgeFactor == 4.0,
        config.topologyDebounce == 1.second,
        config.renewalFraction == 0.4,
        config.announceBackoffs == customAnnouncements,
        config.retryBackoffs == customBackoffs,
        config.knownDevices == customDevices.toSet,
        config == config,
        config.hashCode == config.hashCode,
        config.toString.contains("Configuration"),
        config match
          case Configuration(iw, cp, lp, di, ri, rt, pu, st, pt, sm, cw, bp, it, gh, rs, ia, pf, td, rf, ab, rb, kd) =>
            iw == 1000 && cp == 12345 && lp == 12346 && di == 10.seconds && ri == 15.seconds &&
              rt == 2.minutes && pu == 45.seconds && st == 12.seconds && pt == 1.minute && sm == 30.minutes &&
              cw == 75.milliseconds && bp == 10.milliseconds && it == 45.seconds && gh == 250.milliseconds &&
              rs == 750.milliseconds && ia == 3.0 && pf == 4.0 && td == 1.second && rf == 0.4 &&
              ab == customAnnouncements && rb == customBackoffs && kd == customDevices.toSet
      )
    },
    test("reject invalid incoming windows") {
      for
        zero <- Configuration.make(incomingWindow = 0).exit
        negative <- Configuration.make(incomingWindow = -1).exit
      yield assert(zero)(fails(isSubtype[IllegalArgumentException](anything))) &&
        assert(negative)(fails(isSubtype[IllegalArgumentException](anything)))
    },
    test("accept valid boundary values for ports") {
      for
        minPorts <- Configuration.make(commandPort = 1, listenerPort = 1)
        maxPorts <- Configuration.make(commandPort = 65535, listenerPort = 65535)
      yield assertTrue(
        minPorts.commandPort == 1 && minPorts.listenerPort == 1,
        maxPorts.commandPort == 65535 && maxPorts.listenerPort == 65535
      )
    },
    test("reject invalid command ports") {
      for
        low <- Configuration.make(commandPort = 0).exit
        high <- Configuration.make(commandPort = 65536).exit
      yield assert(low)(fails(isSubtype[IllegalArgumentException](anything))) &&
        assert(high)(fails(isSubtype[IllegalArgumentException](anything)))
    },
    test("reject invalid listener ports") {
      for
        low <- Configuration.make(listenerPort = 0).exit
        high <- Configuration.make(listenerPort = 65536).exit
      yield assert(low)(fails(isSubtype[IllegalArgumentException](anything))) &&
        assert(high)(fails(isSubtype[IllegalArgumentException](anything)))
    },
    test("reject invalid discovery intervals") {
      for
        zero <- Configuration.make(discoveryInterval = Duration.Zero).exit
        negative <- Configuration.make(discoveryInterval = negativeSecond).exit
      yield assert(zero)(fails(isSubtype[IllegalArgumentException](anything))) &&
        assert(negative)(fails(isSubtype[IllegalArgumentException](anything)))
    },
    test("reject invalid refresh intervals") {
      for
        zero <- Configuration.make(refreshInterval = Duration.Zero).exit
        negative <- Configuration.make(refreshInterval = negativeSecond).exit
      yield assert(zero)(fails(isSubtype[IllegalArgumentException](anything))) &&
        assert(negative)(fails(isSubtype[IllegalArgumentException](anything)))
    },
    test("reject invalid registration TTLs") {
      for
        zero <- Configuration.make(registrationTtl = Duration.Zero).exit
        negative <- Configuration.make(registrationTtl = negativeSecond).exit
      yield assert(zero)(fails(isSubtype[IllegalArgumentException](anything))) &&
        assert(negative)(fails(isSubtype[IllegalArgumentException](anything)))
    },
    test("reject invalid push timeouts") {
      for
        zero <- Configuration.make(pushTimeout = Duration.Zero).exit
        negative <- Configuration.make(pushTimeout = negativeSecond).exit
      yield assert(zero)(fails(isSubtype[IllegalArgumentException](anything))) &&
        assert(negative)(fails(isSubtype[IllegalArgumentException](anything)))
    },
    test("reject invalid silence timeouts") {
      for
        zero <- Configuration.make(silenceTimeout = Duration.Zero).exit
        negative <- Configuration.make(silenceTimeout = negativeSecond).exit
      yield assert(zero)(fails(isSubtype[IllegalArgumentException](anything))) &&
        assert(negative)(fails(isSubtype[IllegalArgumentException](anything)))
    },
    test("reject invalid purge timeouts") {
      for
        zero <- Configuration.make(purgeTimeout = Duration.Zero).exit
        negative <- Configuration.make(purgeTimeout = negativeSecond).exit
      yield assert(zero)(fails(isSubtype[IllegalArgumentException](anything))) &&
        assert(negative)(fails(isSubtype[IllegalArgumentException](anything)))
    },
    test("reject invalid settings max ages") {
      for
        zero <- Configuration.make(settingsMaxAge = Duration.Zero).exit
        negative <- Configuration.make(settingsMaxAge = negativeSecond).exit
      yield assert(zero)(fails(isSubtype[IllegalArgumentException](anything))) &&
        assert(negative)(fails(isSubtype[IllegalArgumentException](anything)))
    },
    test("accept zero coalesce windows, burst pacings and guard headrooms") {
      for
        config <- Configuration.make(
          coalesceWindow = Duration.Zero,
          burstPacing = Duration.Zero,
          guardHeadroom = Duration.Zero
        )
      yield assertTrue(
        config.coalesceWindow == Duration.Zero,
        config.burstPacing == Duration.Zero,
        config.guardHeadroom == Duration.Zero
      )
    },
    test("reject invalid coalesce windows") {
      for
        negative <- Configuration.make(coalesceWindow = negativeMillisecond).exit
      yield assert(negative)(fails(isSubtype[IllegalArgumentException](anything)))
    },
    test("reject invalid burst pacings") {
      for
        negative <- Configuration.make(burstPacing = negativeMillisecond).exit
      yield assert(negative)(fails(isSubtype[IllegalArgumentException](anything)))
    },
    test("reject invalid invocation timeouts") {
      for
        zero <- Configuration.make(invocationTimeout = Duration.Zero).exit
        negative <- Configuration.make(invocationTimeout = negativeSecond).exit
      yield assert(zero)(fails(isSubtype[IllegalArgumentException](anything))) &&
        assert(negative)(fails(isSubtype[IllegalArgumentException](anything)))
    },
    test("reject invalid guard headrooms") {
      for
        negative <- Configuration.make(guardHeadroom = negativeMillisecond).exit
      yield assert(negative)(fails(isSubtype[IllegalArgumentException](anything)))
    },
    test("reject invalid response timeouts") {
      for
        zero <- Configuration.make(responseTimeout = Duration.Zero).exit
        negative <- Configuration.make(responseTimeout = negativeSecond).exit
      yield assert(zero)(fails(isSubtype[IllegalArgumentException](anything))) &&
        assert(negative)(fails(isSubtype[IllegalArgumentException](anything)))
    },
    test("reject invalid inactivity factors") {
      for
        zero <- Configuration.make(inactivityFactor = 0.0).exit
        negative <- Configuration.make(inactivityFactor = -1.0).exit
      yield assert(zero)(fails(isSubtype[IllegalArgumentException](anything))) &&
        assert(negative)(fails(isSubtype[IllegalArgumentException](anything)))
    },
    test("reject invalid purge factors") {
      for
        zero <- Configuration.make(purgeFactor = 0.0).exit
        negative <- Configuration.make(purgeFactor = -1.0).exit
      yield assert(zero)(fails(isSubtype[IllegalArgumentException](anything))) &&
        assert(negative)(fails(isSubtype[IllegalArgumentException](anything)))
    },
    test("accept zero topology debounces") {
      for
        config <- Configuration.make(topologyDebounce = Duration.Zero)
      yield assertTrue(config.topologyDebounce == Duration.Zero)
    },
    test("reject invalid topology debounces") {
      for
        negative <- Configuration.make(topologyDebounce = negativeMillisecond).exit
      yield assert(negative)(fails(isSubtype[IllegalArgumentException](anything)))
    },
    test("reject invalid renewal fractions") {
      for
        zero <- Configuration.make(renewalFraction = 0.0).exit
        half <- Configuration.make(renewalFraction = 0.5).exit
      yield assert(zero)(fails(isSubtype[IllegalArgumentException](anything))) &&
        assert(half)(fails(isSubtype[IllegalArgumentException](anything)))
    },
    test("support empty announce backoffs") {
      for
        config <- Configuration.make(announceBackoffs = Nil)
      yield assertTrue(config.announceBackoffs.isEmpty)
    },
    test("reject invalid announce backoffs") {
      for
        zero <- Configuration.make(announceBackoffs = List(1.second, Duration.Zero)).exit
        negative <- Configuration.make(announceBackoffs = List(negativeSecond)).exit
      yield assert(zero)(fails(isSubtype[IllegalArgumentException](anything))) &&
        assert(negative)(fails(isSubtype[IllegalArgumentException](anything)))
    },
    test("support empty retry backoffs") {
      for
        config <- Configuration.make(retryBackoffs = Nil)
      yield assertTrue(config.retryBackoffs.isEmpty)
    },
    test("reject invalid retry backoffs") {
      for
        zero <- Configuration.make(retryBackoffs = List(100.milliseconds, Duration.Zero)).exit
        negative <- Configuration.make(retryBackoffs = List(negativeFiveMilliseconds)).exit
      yield assert(zero)(fails(isSubtype[IllegalArgumentException](anything))) &&
        assert(negative)(fails(isSubtype[IllegalArgumentException](anything)))
    }
  )
