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

import model.*

/**
 * Internal record representing the accumulated state of a light.
 *
 * @param macAddress  The MAC address of the light.
 * @param inetAddress The IP address of the light if known.
 * @param signal      The signal strength of the light if known.
 * @param state       Whether the light is enabled if known.
 * @param brightness  The brightness of the light if known.
 * @param temperature The color temperature of the light if known.
 * @param scene       The scene of the light if known.
 * @param speed       The dynamic scene speed of the light if known.
 * @param color       The color of the light if known.
 * @param home        The home the light belongs to if known.
 * @param room        The room the light belongs to if known.
 * @param module       The module name of the light if known.
 * @param firmware     The firmware version of the light if known.
 * @param group        The group the light belongs to if known.
 * @param device       The device type ID of the light if known.
 * @param registration       The timestamp when the light was registered if ever.
 * @param registeredIp       The IP address of the light when it was registered if ever.
 * @param registeredLocalIp  The IP address of this controller that the light was registered with if ever.
 * @param pushedAt           The timestamp when the light last pushed a change to this controller if ever.
 * @param lastSeen           The timestamp when the light was last seen if ever.
 * @param updatedAt          The timestamp when the light state was last updated if ever.
 * @param settingsUpdatedAt  The timestamp when the light settings were last updated if ever.
 * @param authoritativeUntil The timestamp until which optimistic updates are guarded.
 */
private case class State(
  macAddress: MacAddress,
  inetAddress: Option[InetAddress] = None,
  signal: Option[Signal] = None,
  state: Option[Boolean] = None,
  brightness: Option[Brightness] = None,
  temperature: Option[Temperature] = None,
  scene: Option[Scene] = None,
  speed: Option[Speed] = None,
  color: Option[Color] = None,
  home: Option[Home] = None,
  room: Option[Room] = None,
  module: Option[Module] = None,
  firmware: Option[Firmware] = None,
  group: Option[Group] = None,
  device: Option[Device] = None,
  registration: Option[Long] = None,
  registeredIp: Option[InetAddress] = None,
  registeredLocalIp: Option[String] = None,
  pushedAt: Option[Long] = None,
  lastSeen: Option[Long] = None,
  updatedAt: Option[Long] = None,
  settingsUpdatedAt: Option[Long] = None,
  authoritativeUntil: Option[Long] = None
):

  /** Returns the status of the light if known. */
  def status: Option[Status] = state.map {
    case false => Status.Disabled
    case true =>
      val b = brightness.getOrElse(Brightness.Brightest)
      scene match
        case Some(dynamic: Scene.Dynamic) =>
          Status.Defined.Dynamic(dynamic, speed.getOrElse(Speed.Medium), b)
        case Some(static: Scene.Static) =>
          Status.Defined.Static(static, b)
        case None =>
          temperature match
            case Some(t) =>
              Status.White(t, b)
            case None =>
              color match
                case Some(c) =>
                  Status.Custom(c, b)
                case None =>
                  Status.White(Temperature.Medium, b)
  }

  /**
   * Returns true if the settings of this device were never read or are older than the maximum settings age.
   *
   * @param now            The current time.
   * @param settingsMaxAge The age in milliseconds after which settings are read again.
   */
  def settingsStale(now: Long, settingsMaxAge: Long): Boolean =
    settingsUpdatedAt.forall(_ <= now - settingsMaxAge)

  /**
   * Returns true if this controller should (re-)register with this device.
   *
   * Registration is due if it never happened or has aged past the cutoff, if the device has not pushed anything
   * since the silence cutoff (so the device has evidently forgotten it), or if either end of it changed address.
   *
   * @param cutoff        The time at or before which a registration is considered due for renewal.
   * @param silenceCutoff The time at or before which a registered device's last push means it stopped pushing.
   * @param localIp       The IP address of the local interface that currently reaches this device, if known.
   */
  def needsRegistration(cutoff: Long, silenceCutoff: Long, localIp: Option[String]): Boolean =
    val expired = registration.forall(_ <= cutoff)
    val silent = registration.exists(registered => pushedAt.fold(registered)(Math.max(_, registered)) <= silenceCutoff)
    val deviceMoved = inetAddress.isDefined && registeredIp != inetAddress
    val controllerMoved = localIp.exists(ip => registeredLocalIp.exists(_ != ip))
    expired || silent || deviceMoved || controllerMoved

  /**
   * Merges a set of changes into this device.
   *
   * @param inetAddress The internet address the changes originated from.
   * @param changes     The changes to merge into this device.
   * @return The merged device state.
   */
  def merge(inetAddress: InetAddress, changes: Changes): State = changes match
    case pilot: Changes.Pilot if pilot.pushed =>
      val pushed = Some(pushedAt.fold(pilot.timestamp)(Math.max(_, pilot.timestamp)))
      mergeChanges(inetAddress, pilot).copy(pushedAt = pushed)
    case other => mergeChanges(inetAddress, other)

  /**
   * Merges a set of changes into this device, without regard to whether they were pushed.
   *
   * @param inetAddress The internet address the changes originated from.
   * @param changes     The changes to merge into this device.
   * @return The merged device state.
   */
  private def mergeChanges(inetAddress: InetAddress, changes: Changes): State = changes match
    case registered: Changes.Registered => mergeRegistered(inetAddress, registered)
    case settings: Changes.Settings =>
      if settingsUpdatedAt.fold(false)(_ > settings.timestamp) then
        copy(lastSeen = Some(lastSeen.fold(settings.timestamp)(Math.max(_, settings.timestamp))))
      else mergeSettings(inetAddress, settings)
    case other =>
      if updatedAt.fold(false)(_ > other.timestamp) then
        copy(lastSeen = Some(lastSeen.fold(other.timestamp)(Math.max(_, other.timestamp))))
      else other match
        case updates: Changes.Updates => mergeUpdates(inetAddress, updates)
        case pilot: Changes.Pilot =>
          val isGuardedSource = pilot.source.fold(true) {
            case Source.Heartbeat => true
            case Source.Udp => true
            case _ => false
          }
          if authoritativeUntil.fold(false)(_ > changes.timestamp) && isGuardedSource then
            copy(
              inetAddress = Some(inetAddress),
              signal = Some(pilot.signal),
              lastSeen = Some(lastSeen.fold(changes.timestamp)(Math.max(_, changes.timestamp)))
            )
          else
            val base = if pilot.source.exists(s => s != Source.Heartbeat && s != Source.Udp) then
              copy(authoritativeUntil = None)
            else this
            base.mergePilot(inetAddress, pilot)
        case _: Changes.Registered | _: Changes.Settings => this

  /**
   * Merges a registration change into this device.
   *
   * @param inetAddress The internet address the changes originated from.
   * @param changes     The registration changes to merge into this device.
   * @return The merged device state.
   */
  private def mergeRegistered(inetAddress: InetAddress, changes: Changes.Registered): State =
    copy(
      inetAddress = Some(inetAddress),
      registration = Some(registration.fold(changes.timestamp)(Math.max(_, changes.timestamp))),
      registeredIp = Some(inetAddress),
      registeredLocalIp = changes.localIp.orElse(registeredLocalIp),
      lastSeen = Some(lastSeen.fold(changes.timestamp)(Math.max(_, changes.timestamp)))
    )

  /**
   * Merges an update change into this device.
   *
   * @param inetAddress The internet address the changes originated from.
   * @param changes     The update changes to merge into this device.
   * @return The merged device state.
   */
  private def mergeUpdates(inetAddress: InetAddress, changes: Changes.Updates): State =
    val newState = changes.update match
      case Update.Enabled(enabled) =>
        copy(state = Some(enabled))
      case Update.Brightness(brightness) =>
        copy(
          state = Some(true),
          brightness = Some(brightness)
        )
      case Update.Temperature(temperature) =>
        copy(
          state = Some(true),
          temperature = Some(temperature),
          scene = None,
          speed = None,
          color = None
        )
      case Update.Color(color) =>
        copy(
          state = Some(true),
          temperature = None,
          scene = None,
          speed = None,
          color = Some(color)
        )
      case Update.Scene(scene) =>
        scene match
          case dynamic: Scene.Dynamic =>
            copy(
              state = Some(true),
              temperature = None,
              scene = Some(dynamic),
              speed = speed.orElse(Some(Speed.Medium)),
              color = None
            )
          case static: Scene.Static =>
            copy(
              state = Some(true),
              temperature = None,
              scene = Some(static),
              speed = None,
              color = None
            )
      case Update.Dynamic(scene, speed) =>
        copy(
          state = Some(true),
          temperature = None,
          scene = Some(scene),
          speed = Some(speed),
          color = None
        )
      case Update.Speed(speed) =>
        scene match
          case Some(_: Scene.Dynamic) =>
            copy(speed = Some(speed))
          case _ =>
            this
      case Update.Status(status) =>
        status match
          case Status.Disabled =>
            copy(state = Some(false))
          case Status.White(temp, b) =>
            copy(
              state = Some(true),
              brightness = Some(b),
              temperature = Some(temp),
              scene = None,
              speed = None,
              color = None
            )
          case Status.Defined.Static(scn, b) =>
            copy(
              state = Some(true),
              brightness = Some(b),
              temperature = None,
              scene = Some(scn),
              speed = None,
              color = None
            )
          case Status.Defined.Dynamic(scn, spd, b) =>
            copy(
              state = Some(true),
              brightness = Some(b),
              temperature = None,
              scene = Some(scn),
              speed = Some(spd),
              color = None
            )
          case Status.Custom(clr, b) =>
            copy(
              state = Some(true),
              brightness = Some(b),
              temperature = None,
              scene = None,
              speed = None,
              color = Some(clr)
            )
    newState.copy(
      inetAddress = Some(inetAddress),
      updatedAt = Some(changes.timestamp),
      authoritativeUntil = Some(changes.timestamp + changes.guardDurationMillis)
    )

  /**
   * Merges a set of settings changes into this device.
   *
   * @param inetAddress The internet address the changes originated from.
   * @param changes     The setting changes to merge into this device.
   * @return The merged device state.
   */
  private def mergeSettings(inetAddress: InetAddress, changes: Changes.Settings): State = copy(
    inetAddress = Some(inetAddress),
    home = changes.home.getOrElse(home),
    room = changes.room.getOrElse(room),
    module = changes.module.orElse(module),
    firmware = changes.firmware.orElse(firmware),
    group = changes.group.getOrElse(group),
    device = changes.device.orElse(device),
    lastSeen = Some(lastSeen.fold(changes.timestamp)(Math.max(_, changes.timestamp))),
    settingsUpdatedAt = Some(changes.timestamp)
  )

  /**
   * Merges a set of pilot changes into this device.
   *
   * @param inetAddress The internet address the changes originated from.
   * @param changes     The pilot changes to merge into this device.
   * @return The merged device state.
   */
  private def mergePilot(inetAddress: InetAddress, changes: Changes.Pilot): State =
    val newBrightness = changes.brightness.orElse(brightness).orElse(Some(Brightness.Brightest))
    val (newScene, newSpeed, newTemp, newColor) =
      changes.scene match
        case Some(dynamic: Scene.Dynamic) =>
          (Some(dynamic), changes.speed.orElse(speed).orElse(Some(Speed.Medium)), None, None)
        case Some(static: Scene.Static) =>
          (Some(static), None, None, None)
        case None =>
          changes.color.filter(c => c.red > 0 || c.green > 0 || c.blue > 0) match
            case Some(clr) =>
              (None, None, None, Some(clr))
            case None =>
              changes.temperature match
                case Some(temp) =>
                  (None, None, Some(temp), None)
                case None =>
                  changes.color match
                    case Some(clr) if clr.cool > 0 || clr.warm > 0 =>
                      val derivedTemp =
                        if clr.cool > 0 && clr.warm == 0 then Temperature.Coolest
                        else if clr.warm > 0 && clr.cool == 0 then Temperature.Warmest
                        else
                          val total = clr.cool + clr.warm
                          val kelvin = Temperature.Warmest + {
                            (clr.cool.toDouble / total) * (Temperature.Coolest - Temperature.Warmest)
                          }.toInt
                          Temperature.from(kelvin).getOrElse(Temperature.Medium)
                      (None, None, Some(derivedTemp), None)
                    case Some(clr) =>
                      (None, None, None, Some(clr))
                    case None =>
                      val updatedSpeed = if scene.exists(_.isDynamic) then changes.speed.orElse(speed) else speed
                      (scene, updatedSpeed, temperature, color)
    copy(
      inetAddress = Some(inetAddress),
      signal = Some(changes.signal),
      state = Some(changes.state),
      brightness = newBrightness,
      temperature = newTemp,
      scene = newScene,
      speed = newSpeed,
      color = newColor,
      lastSeen = Some(lastSeen.fold(changes.timestamp)(Math.max(_, changes.timestamp))),
      updatedAt = Some(changes.timestamp)
    )

  /** Returns this device state as a light. */
  def toLight: Light = Light(
    macAddress,
    status,
    inetAddress.flatMap(inetAddress => IpAddress.from(inetAddress.getHostAddress).toOption).map { ipAddress =>
      Info(
        ipAddress = ipAddress,
        signal = signal,
        home = home,
        room = room,
        module = module,
        firmware = firmware,
        group = group,
        device = device
      )
    }
  )
