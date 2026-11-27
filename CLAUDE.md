# CLAUDE.md

This file provides guidance to Claude Code (claude.ai/code) when working with code in this repository.

## Project

Scala 3 infrastructure for controlling WiZ Connected smart lights over their local UDP JSON-RPC protocol. Built with
sbt, ZIO 2 (effects, layers, streams), circe (JSON), and Netty (UDP sockets).

## Commands

```bash
sbt compile                     # compile all modules
sbt test                        # run all tests (zio-test)
sbt backend/test                # test one module (apiJVM, apiJS, backend, server)
sbt "backend/testOnly *RequestSpec"                       # run a single spec
sbt "apiJVM/testOnly *BrightnessSpec -- -t \"from\""      # run tests whose name matches
sbt coverage test coverageReport                          # scoverage report
```

No formatter or linter is configured.

## Modules

- **api** (`net.wayfarerx.wizlights`): cross-built for JVM and Scala.js (`CrossType.Pure`), so it must stay
platform-neutral (no `java.net`, Netty, etc.). Contains:
  - `model`: domain values (`Light`, `MacAddress`, `Brightness`, `Color`, `Scene`, `Update`, …).
  - `service.Lighting`: the public service trait. It has many `update`/`updateAll` overloads, disambiguated with `@targetName`, and they all reduce to `updateAll(macs, Update)`.
- **backend** (`net.wayfarerx.wizlights.backend`): JVM implementation of `Lighting`. Depends on `apiJVM`.
- **server** (`net.wayfarerx.wizlights.server`): planned zio-http front end. Depends on `backend`. It currently has no sources.

## Code conventions

- **Validated values** are `opaque type X <: Int = Int` (or similar). Each companion has `from(...): Either[String, X]` (pure), `make(...): IO[IllegalArgumentException, X]` (effectful), and circe `given Encoder`/`Decoder` instances, where the decoder calls `from`. See `model/Brightness.scala`.
- **Configuration** uses a `private` case-class constructor with `make(...): IO[IllegalArgumentException, Configuration]`, which validates fields by chaining `validate`.
- **Services** follow the ZIO pattern of a `trait` plus a `final class XLive private(...)`. The companion object provides `make(...): URIO[Scope, X]` / `RIO[Scope, X]` for construction with explicit dependencies, and `val layer: ZLayer[...]` reads them from the environment. Background work is attached with `.forkScoped`, so it stops when the layer's scope closes. `NetworkLive` lives in `network/Network.scala`, next to its trait. Internal collaborators in `main` are `private final class`es without traits or layers. Those with state are built by a companion `make` (`Devices`, `Dispatcher`); the rest are constructed directly (`Receiver`, `Registrar`, `Housekeeper`).
- Most public service methods return `UIO`. Errors are logged (`ZIO.logWarning`/`logInfoCause`) and swallowed instead of being surfaced.
- Scala 3 syntax throughout: braceless indentation, `then`/`do`, `for … yield` with `=` bindings. All sources start with the Apache 2.0 license header and use chained package clauses (`package net.wayfarerx.wizlights` / `package backend` / `package main`).
- Public and private members have Scaladoc. Overridden methods in implementations use a short `/* ... */` comment instead.
- Tests are `object XSpec extends ZIOSpecDefault` and use `suite`/`test`/`assertTrue`. Each model type has a matching spec, as do `Configuration`, `protocol` (`RequestSpec`, `ResponseSpec`) and `network` (`NetworkSpec`, `SocketSpec`, `TopologySpec`, `InterfaceSpec`). The `main` package has no specs yet.

## Backend architecture

Layer graph: `Configuration` → `NetworkLive.layer` (needs `Configuration`) → `LightingLive.layer` (needs `Configuration & Clock & Network`) → `Lighting`.

### `protocol`
Typed WiZ JSON-RPC messages with circe codecs. `Request` subtypes (`GetPilotRequest`, `SetPilotRequest`, `GetSystemConfigRequest`, `RegistrationRequest`) carry an optional `id`, which is used for correlation (`withId`). `Response` subtypes hold `Either[error, payload]`. Method names and JSON keys are constants in `protocol/package.scala`. `SetPilotRequest.from(update)` maps a model `Update` to the wire format.

### `network`
- `Network` trait: `publish(Outgoing)`, `subscribe` (a scoped stream of `Incoming`), `events` (a `UStream[Event]` of topology changes), and `localhost(target)` (the MAC and IP of the local interface on the target's subnet, which is used for registration).
- `NetworkLive` owns a Netty event loop and two UDP `Socket`s: the command port (38899, which bulbs listen on) and the listener port (38900, which bulbs push `syncPilot`/`firstBeat` to after registration). Both feed one sliding `Hub[Incoming]`. `publish` resolves the message's destinations from the current topology and writes straight from the command socket (no outgoing queue). Write failures are logged per address.
- `Socket.make` binds inside `ZStream.asyncScoped` so the Netty `Handler` can `emit` received packets without `Unsafe`. The bound channel is handed back to `make` through a `Promise`, and the stream is run in a scoped fiber that publishes to the hub.
- `Topology` is a snapshot of local IPv4 `Interface`s (MAC, address, prefix, broadcast address), held in a `SubscriptionRef`. It is discovered once at startup and then every `refreshInterval`. `interfaceFor` picks the longest matching prefix. `Outgoing.Broadcast` resolves to the interfaces' broadcast addresses (or `255.255.255.255` if none are known), and `Outgoing.Send` targets explicit IPs.
- `events` diffs consecutive topologies into `Event.Deactivated`/`Event.Activated` (deactivations first). Each run of the stream subscribes independently, so one instance can be shared by any number of clients. Changes to broadcast addresses alone emit nothing.

### `main` (the `Lighting` implementation)
`LightingLive` only answers queries from `Devices` and forwards updates to `Dispatcher`. `LightingLive.make` wires up the collaborators below and passes them their timings from `Configuration`, converted with `Duration.fromScala`.
- **`Devices`**: a `Ref.Synchronized[Map[MacAddress, State]]` of per-device `State`, plus a `Hub` of `(Light, Option[Source])` events for `subscribe`. `merge(inetAddress, changes, …)` applies `Changes`, keeps IP addresses unique by clearing the IP from any other device that has it, and publishes when the `Light` changes. Lookups by IP search the map.
- **`Changes`**: what a response means for a device: `Settings` (from `getSystemConfig`/`firstBeat`), `Pilot` (from `getPilot`/`syncPilot`), `Registered`, and `Updates` (optimistic). Only an invalid MAC address (or signal, for `Pilot`) rejects a payload. Invalid metadata fields are logged and dropped, invalid home/room/group IDs are treated as unassigned, and brightness, temperature, speed and color components are clamped into range.
- **`Dispatcher`**: outgoing requests. Each target gets an `Invocation` with a unique correlation id and a forked fiber. Requests without an update are paced `burstPacing` apart across targets, and updates are held back until `coalesceWindow` has passed since the device's previous update. The fiber then sends the request before each entry of `retryWaits` (`retryBackoffs` plus the last backoff repeated, or `responseTimeout` if there are none) and gives up when they run out. A response with a matching id completes the invocation and interrupts the fiber. A new update cancels the device's in-flight invocations. `expireStale` drops invocations older than `invocationTimeout`.
- **Optimistic updates**: `sendUpdate` applies the update to `State` right away with an `authoritativeUntil` guard. The guard lasts for the sum of `retryWaits` plus `guardHeadroom`. Until it expires, conflicting reported state is ignored, so the UI doesn't flicker back. When the bulb acknowledges or the update times out, `reconcile` clears the guard and re-reads with `getPilot`. A `syncPilot` from another source cancels in-flight updates.
- **`Receiver`**: `network.subscribe` → `deviceOf` (MAC from payload, else by invocation id, else by IP) → `groupByKey` so each device is handled sequentially → `handle` dispatches by response type. `Dispatcher.complete` sorts each response into a `Completion`: `Answered`, `Unsolicited`, or `Stale`, where stale only marks the device seen. Settings older than `settingsMaxAge` are read again.
- **`Registrar`**: keeps the `registration` subscription alive. It checks every `registrationTtl / 2` and renews a registration when it is older than 45% of the TTL, or when the device's IP or this controller's local IP has changed since it was made. `force` re-registers regardless, which happens on `firstBeat` and topology changes.
- **`Housekeeper`**: background loops forked with `forkScoped` from `run`. `announce` runs once at start-up. `discover` runs every `discoveryInterval`: it broadcasts `getPilot`, probes silent devices, includes `knownDevices` for other subnets, and marks devices silent for 2.5 intervals disconnected. `purge` runs every interval × π: it drops devices past `purgeTimeout`, expires stale invocations, and re-reads settings older than `settingsMaxAge`. Network `events`, debounced by 500 ms, force re-registration and discovery.
- Times are wall-clock milliseconds from `clock.millis` (`Clock.currentTime`, in `main/package.scala`), so tests can control them with `TestClock`.
