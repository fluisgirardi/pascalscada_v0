##### Introduction

Several processes, on one machine or on several, run the same application with the same protocol drivers. With redundancy only one of them, the **master**, talks to the device (PLC, OPC UA server, MQTT broker…); the others are **followers**: their tags get the values the master reads, their writes and reads are done by the master, and when the master goes away one of them takes over.

Typical uses:

- A second instance of the HMI on the same machine (or one per remote session, as lazWebDesktop does) without opening a second connection to the PLC — serial ports are exclusive, and many PLCs limit their connections.
- Two (or more) SCADA stations where a standby station takes over when the main one fails, still with a single connection to each PLC.

Everything is per driver: each driver elects on its own, so a process may be the master of one PLC and a follower of another.

##### Quick start (one machine)

On the driver, in the Object Inspector:

| Property | Value |
|---|---|
| `Redundancy.Mode` | `rmAuto` |
| `Redundancy.Group` | a name for the group, e.g. `line1-plc` (empty: `<executable>/<form>.<driver>`, so the same program elects with itself) |

Run the program twice. The first process becomes the master and connects; the second one follows. Close (or kill) the first one and the second takes over in well under a second. Nothing else in the project changes: tags, HMI controls, scales and events work as before.

The example `examples/laz_redundancy` shows it working (see the end of the page).

##### Modes and roles

`Redundancy.Mode`:

| Mode | Behaviour |
|---|---|
| `rmDisabled` (default) | No redundancy: the driver works alone (role `rrStandalone`). |
| `rmAuto` | Becomes the master when there is none, otherwise follows. |
| `rmPreferMaster` | Like `rmAuto`, but when it finds another master it follows it for `PreemptDelay` ms and then asks it to hand the role over. |
| `rmFollowerOnly` | Never becomes the master; with no master it keeps looking for one. |

`RedundancyRole` (read-only) is `rrStandalone`, `rrElecting` (looking for the master), `rrMaster` or `rrFollower`. `OnRedundancyRoleChange` is called on the main thread when it changes.

Other properties of `Redundancy`:

| Property | Default | Meaning |
|---|---|---|
| `RequestTimeout` | 5000 | ms a follower waits for the master to answer a write or a read. |
| `RetryInterval` | 200 | ms between two attempts to find (or become) the master. |
| `PreemptDelay` | 2000 | `rmPreferMaster`: how long it follows before asking for the role. |
| `SharedSecret` | empty | See [Security](#security). |
| `Transport` | empty | Empty: the processes of this machine. A `TRedundancyManager`: between machines. |

###### Environment variables

| Variable | Effect |
|---|---|
| `PASCALSCADA_REDUNDANCY` | `auto`, `master` (= prefer master) or `follower`: overrides `Redundancy.Mode` of every driver whose mode is not `rmDisabled`. |
| `PASCALSCADA_REDUNDANCY_SECRET` | Overrides `Redundancy.SharedSecret` of every driver. |
| `PASCALSCADA_REDUNDANCY_HOST` | Which item of `TRedundancyManager.Hosts` this machine is (wins over `ThisHost`). |

So the same executable can be started as the preferred master on one machine and as a pure follower somewhere else without a rebuild. In code, the global `RedundancyModeOverride` (unit `redundancytypes`) does the same as `PASCALSCADA_REDUNDANCY`; set it before the forms are created.

A driver with `rmDisabled` is never touched by the overrides: redundancy is something the project opts into, driver by driver.

##### What a follower does

**Tags.** A follower keeps its tags as usual. For each tag the master creates an internal copy (shared by all followers asking for the same address), scans it at the fastest update time asked for, and pushes value, quality and age to the followers. The follower stamps the values when they arrive. With no master the tags report `ioGatewayUnavailable`.

**Writes and reads.** A write (asynchronous through the tag or synchronous through the driver) and a synchronous read are sent to the master, which does them on the device and returns the result. With no master, or after `RequestTimeout`, the result is `ioGatewayUnavailable`. A write that was in flight when the master died is **not** replayed by the new master: the application decides whether to repeat it.

**The [communication port](/communication-ports/).** The port of a follower never opens the device: it *stands by* (`RedundancyStandby = True`). `Active` keeps what the project asked for, so the port opens by itself when this process takes over (and closes again when it hands the role over). While it stands by:

- `ReallyActive` tells whether **the master** is connected to the device (false with no master), so status indicators keep working;
- `OnCommPortOpened` fires when the master reaches the device, `OnCommPortDisconnected` when it loses it or the master goes away, and `OnCommPortClosed` when `Active` turns false. Only changes fire events.

A port shared with a driver that is not redundant stays open. A port with several drivers stands by only while none of them may use the device.

**Drivers without a port** (OPC UA, MQTT, Codesys) drop their session when they become followers and connect at once when they become the master. `DeviceConnected` on the driver answers the master's connection state on a follower and the driver's own state otherwise.

At design time there is no redundancy: the IDE always talks to the device (Tag Builders, browsing).

##### Election inside a machine

The default transport uses the operating system:

| OS | Election | Channel |
|---|---|---|
| Linux | abstract Unix socket (released by the kernel when the process dies) | the same socket; the peer's user is checked with `SO_PEERCRED` |
| FreeBSD, macOS | `flock` on a file in a 0700 folder of the user | a Unix socket in that folder |
| Windows | named mutex `Local\pascalscada-redundancy-<hash>` | named pipe (overlapped I/O) |

The endpoint name is a hash of the group, so any group name is valid. A process that crashes releases the group at once: there is no timeout to wait for.

On Windows the mutex is per logon session (`Local\`): processes of different Windows sessions (RDS) do not elect against each other. Followers connect through the pipe, whose name is global, so `rmFollowerOnly` processes in other sessions do work.

##### Between machines: TRedundancyManager {#TRedundancyManager}

Drop a `TRedundancyManager` (Utils palette) in the project and point the drivers' `Redundancy.Transport` at it. Each driver still elects by its own `Redundancy.Group`; the manager decides **on which machine** the master of each group is, and inside that machine the processes elect as described above.

```
   machine pc1 (priority 2)                  machine pc2 (priority 1)
 ┌────────────────────────────┐            ┌────────────────────────────┐
 │ process A: master ──── PLC │            │ process C: follower        │
 │ process B: follower (local)│            │ process D: follower        │
 │ gateway pc1 ◄──────────────┼─── TCP ───►┼─────────────── gateway pc2 │
 └────────────────────────────┘            └────────────────────────────┘
   heartbeats both ways; C and D reach the master A through the gateways
```

###### Configuration

The same on every machine (the form is the same, so it usually is):

| Property | Default | Meaning |
|---|---|---|
| `Hosts` | — | The machines: `HostName`, `Address` (IP or DNS name; empty: `HostName`), `Port` (5052), `Priority` (higher wins). |
| `ThisHost` | empty | Which item of `Hosts` this machine is. `PASCALSCADA_REDUNDANCY_HOST` wins; with both empty, the system's host name. |
| `SharedSecret` | — | **Required.** Without it the manager does not run (logged). |
| `HeartbeatInterval` | 500 | ms between two state messages of a gateway. |
| `HeartbeatTimeout` | 2000 | A machine not heard for that long is taken as gone. |
| `Preempt` | true | A better machine takes the role back (see below). |
| `PreemptDelay` | 10000 | How long the better machine must stay a candidate before it does. |
| `Quorum` | 0 | Machines (this one included) that must see each other for a master to exist. 0: no quorum. |

The properties apply when the first driver starts using the manager: change them before enabling the redundancy of the drivers.

###### How it works

- **One gateway per machine.** The first process of the machine that uses the manager opens its gateway (a local election, so it moves to another process if that one ends); it listens on the TCP `Port` of its `Hosts` item. The other processes tell it which groups they are in and whether they may be the master.
- **Heartbeats.** Each gateway connects to every other machine and, every `HeartbeatInterval`, tells which groups have a candidate and which have the master on its machine. Gateways authenticate both ways with HMAC-SHA256 over random challenges; the secret never travels. A machine with another secret, or not in `Hosts`, is refused.
- **Election, per group:**
    - the master goes to the machine of the highest `Priority` (tie: the lower `HostName`) among the reachable ones that have a candidate (a driver with `rmAuto` or `rmPreferMaster`);
    - a machine that has the master keeps it, even if a better one appears — unless `Preempt` is on and the better machine stays a candidate for `PreemptDelay`: then the role is handed over (the delay lets the better machine settle after a restart, and avoids flapping);
    - if two machines have the master (a network split that heals), the worse one yields;
    - with `Quorum` > 0, a machine that does not see that many machines (itself included) has no master and leaves the role if it had it. With two machines, `Quorum = 2` means "never two masters, but no master when the link fails"; with three machines, `Quorum = 2` keeps the majority side running;
    - at start, a gateway waits to hear the other machines (at most `HeartbeatTimeout`) before it elects itself.
- **Followers of other machines** connect over TCP to the gateway of the master's machine, which relays the frames to the master process. Followers of the master's machine connect to it locally.

###### Network checklist

- Open the TCP `Port` of each machine in its firewall for the other machines.
- All machines must have the same `Hosts` (names, priorities and ports) and the same `SharedSecret`.
- The traffic is authenticated but **not encrypted**: use a control network or a VPN between the stations.
- Failover time ≈ `HeartbeatTimeout` + one `HeartbeatInterval` + the new master's connection to the device.

##### Security {#security}

**Inside a machine** an empty `SharedSecret` means only processes of the same OS user form the group (Linux checks the peer's user; on BSD/macOS the folder is private to the user; on Windows the pipe is checked against the user's SID). With a secret, master and follower prove to each other that they know it (HMAC-SHA256 over random challenges), and on Linux and Windows processes of other users may join. On BSD/macOS the group is always per user.

A master also refuses a follower whose driver is of another class.

**Between machines** the manager's `SharedSecret` is required; the drivers' `Redundancy.SharedSecret` still applies to the master/follower handshake that goes through the relay.

A follower can make the master write to the device: anyone who can join the group can write. Keep the secrets out of reach of the operators and use the user management of the HMI as usual.

##### lazWebDesktop {#lazWebDesktop}

lazWebDesktop opens each exported form (`/tela/<class>`) in a process of its own, started inside the session of a web user. Without redundancy each of those processes would open its own connection to every PLC. With it:

1. Set `Redundancy.Mode = rmAuto` (and a `Redundancy.Group` if two drivers of the project talk to the same device) on the drivers.
2. In the `.lpr`, before the forms are created, keep the session processes from ever becoming the master — they end when the user logs out:

```pascal
uses ..., wd_sessionapp, wd_lclsession, redundancytypes;

begin
  Application.Initialize;
  if WDIsSessionProcess then
    RedundancyModeOverride:=rmFollowerOnly;
  if not WDRunSessionForm then
    Application.CreateForm(TFormMain, FormMain);
  Application.Run;
end.
```

The master process of the webdesktop owns the connections; every form of every session gets its values and writes through it. The drivers must be created in the session process too (on the exported form or on a data module the form creates), as in any PascalSCADA project.

##### For driver authors

Drivers need nothing to be redundant: the base `TProtocolDriver` gates scans, reads and writes. Drivers that talk to the device outside of those (when a tag is added, when connecting) should:

- check `DeviceAccessAllowed` before touching the device;
- override `DeviceAccessChanged(Allowed)` (called on the agent thread) to drop or open a session that does not live in a `TCommPortDriver`;
- override `LocalDeviceConnected` to tell whether their own session is up (it is what the master sends to the followers);
- in a `TCommPortDriver` descendant, override `LocalReallyActive`, not `ReallyActive`, for the state of the device itself.

##### Limitations

- On the master, the internal copies of the followers' tags appear in `TagCount`/`Tag[]` of the driver.
- The state shown on followers comes from the port (or `DeviceConnected` for port-less drivers); a port-less driver has no port to fire events.
- No encryption on the network.
- `TRedundancyManager` settings apply only before its first use.

##### Related examples

* `examples/laz_redundancy` — a Modbus TCP driver (`127.0.0.1:1502`) with `Redundancy.Mode = rmAuto`, a holding register, the role, the port state and its events in a log, the mode chosen at run time and a "Between machines" box that points the driver at a `TRedundancyManager` with two hosts on `127.0.0.1` (start one instance with `PASCALSCADA_REDUNDANCY_HOST=pc1` and another with `pc2`). Run it twice and close the master to see the takeover.
