# Watchdog Architecture

The watchdog is a small Rust binary (`cardano-watchdog`) that sits between the Electron main process and the two Cardano backends (cardano-node and cardano-wallet). Its job is to own the lifetimes of both backends, restart the wallet if it crashes, shut everything down cleanly when Daedalus exits, and surface runtime metrics to the frontend.

---

## Process tree

```
Electron main process (Node.js)
└── cardano-watchdog          ← Rust binary, child of Electron
    ├── cardano-node          ← child of watchdog
    └── cardano-wallet        ← child of watchdog
```

Electron spawns exactly one watchdog. The watchdog spawns node and wallet. Neither backend is a direct child of Electron, so Electron never needs to know their PIDs to send them signals — that is all the watchdog's responsibility.

---

## How Daedalus starts the watchdog

### 1. `CardanoNode.ts` calls `startWatchdog()`

`source/main/cardano/CardanoNode.ts` is the top-level state machine for the Cardano backends. When it enters the `STARTING` state it calls `startWatchdog()` (from `CardanoWatchdog.ts`).

`startWatchdog()` does three things before returning a promise:

1. Picks two free TCP ports (one for cardano-node P2P, one for cardano-wallet REST API) using an ephemeral `net.createServer()` bind.
2. Builds the full argument lists for both backends (`buildNodeArgs`, `buildWalletArgs`).
3. Assembles a `WatchdogConfig` JSON object and spawns the watchdog binary with `stdio: ['pipe', 'pipe', 'pipe']`.

### 2. Config is delivered via stdin

The very first line written to the watchdog's stdin is the JSON config:

```jsonc
{
  "node": {
    "exe": "/nix/store/.../cardano-node",
    "args": ["run", "--socket-path", "...", "--topology", "...", ...],
    "state_dir": "/state/mainnet",
    "socket_path": "/state/mainnet/cardano-node.socket"   // Unix
                // or "\\\\.\pipe\\cardano-node.socket"    // Windows
  },
  "wallet": {
    "exe": "/nix/store/.../cardano-wallet",
    "args": ["serve", "--port", "44123", "--node-socket", "...", ...],
    "state_dir": "/state/mainnet",
    "api_port": 44123,
    "restart_delay_ms": 1000,          // default
    "max_restart_attempts": 10         // default
  },
  "node_log_file": "/logs/node.log",
  "wallet_log_file": "/logs/cardano-wallet.log"
}
```

The watchdog reads this first line in `main.rs`, deserializes it, then hands it to `supervisor::run()`. Subsequent stdin lines are treated as commands (see below).

### 3. `startWatchdog()` returns a promise that resolves on `wallet_ready`

The TypeScript side reads newline-delimited JSON events from the watchdog's stdout. The promise returned by `startWatchdog()` resolves with a `WatchdogHandle` only when the watchdog emits `wallet_ready` — i.e., when the wallet's HTTP API is actually accepting connections. `CardanoNode.ts` stores this handle as `this._node` and then calls `this._handleCardanoNodeMessage({ ReplyPort: handle.walletPort })` to tell the renderer which port to use.

If the promise rejects (startup timeout, `wallet_unrecoverable`, fatal error), `CardanoNode.ts` transitions to `ERRORED` and schedules a restart.

---

## Supervisor state machine

```mermaid
stateDiagram-v2
    [*] --> ChainStatus : watchdog starts

    ChainStatus --> WaitingForCommand : has_chain = false
    ChainStatus --> NodeStarting : has_chain = true

    WaitingForCommand --> MithrilSync : start_mithril cmd
    WaitingForCommand --> NodeStarting : start_node cmd

    MithrilSync --> NodeStarting : completed / cancelled

    state NodeStarting {
        [*] --> OpeningChainDb : openingChainDb
        OpeningChainDb --> OpeningImmutableDb : openingImmutableDb
        OpeningImmutableDb --> OpenedImmutableDb : openedImmutableDb
        OpenedImmutableDb --> OpeningVolatileDb : openingVolatileDb
        OpeningVolatileDb --> OpenedVolatileDb : openedVolatileDb
        OpenedVolatileDb --> OpeningLedgerDb : openingLedgerDb
        OpeningLedgerDb --> ReplayingLedger : replayingLedger (if replay needed)
        OpeningLedgerDb --> OpenedLedgerDb : openedLedgerDb (no replay)
        ReplayingLedger --> OpenedLedgerDb : openedLedgerDb
        OpenedLedgerDb --> [*] : chainDbReady
    }

    NodeStarting --> MithrilSync : start_mithril cmd (replay too slow)
    NodeStarting --> WalletStarting : chainDbReady

    state WalletStarting {
        [*] --> AwaitingPort : wallet spawned
        AwaitingPort --> [*] : port open (wallet_ready)
        AwaitingPort --> AwaitingPort : wallet crashed (restart with delay)
        AwaitingPort --> [*] : max_restart_attempts (wallet_unrecoverable)
    }

    WalletStarting --> Ready : wallet_ready

    Ready --> [*] : stop cmd / node exit / wallet_unrecoverable
    NodeStarting --> [*] : stop cmd / node exit
    WaitingForCommand --> [*] : stop cmd
```

`chainDbReady` is the authoritative gate on **all platforms** before wallet startup begins. The watchdog parses cardano-node's log output (stdout/stderr) in `pipe_to_log` and feeds startup phases into a channel consumed by the `'node_starting` loop. The state machine transitions through each sub-state in order; unexpected transitions are logged as warnings. `replayingLedger` is optional — it is skipped when the node has a recent ledger snapshot and no replay is needed.

> **Why not the socket file?** On Windows, cardano-node communicates via a Named Pipe which does not appear as a filesystem entry, so a socket-file poll would return immediately regardless of startup progress. Using `chainDbReady` from the log parser gives a single consistent signal on both platforms.

---

## What the watchdog monitors and restarts

### cardano-node

Apart from the peer watch below, which restarts a node that is still running, the watchdog **does not restart** cardano-node. It monitors it with a watch channel; if node exits at any point, the watchdog stops the wallet, emits `node_exited`, and shuts down. Node exit is treated as unrecoverable — Daedalus will restart the whole stack via `CardanoNode.ts`.

The watchdog waits for `chainDbReady` from the node log parser before starting the wallet (see state machine above).

#### Topology names (Windows)

On Windows, a DNS lookup made by cardano-node can wait for a reply that never comes, and while it does the node does not stop when asked to ([ouroboros-network#5448](https://github.com/IntersectMBO/ouroboros-network/issues/5448)). With `node.resolve_topology` set, which the generator does for Windows only, the watchdog resolves the names in the topology file given by `--topology` before every node start and gives the node a copy that holds addresses.

- Every access point with a `port` whose `address` is not an IP literal is a name; an access point without a `port` is left to the node. Each distinct name is resolved by the operating system resolver on a thread of its own, in parallel, within `node.resolve_timeout_ms` (default 5000). A lookup that has not returned by then is abandoned.
- Each name becomes one access point per address, with the same port, in the same list. Unspecified addresses (`0.0.0.0`, `::`) are dropped, because the node rejects a topology that holds one, and an answer with only those counts as no answer. A name that has IPv4 addresses gets only those; IPv6 addresses are used only for a name that has no IPv4 address.
- The copy is written atomically to `<state_dir>/topology-resolved.json`, and `--topology` is replaced in the arguments for that start only. `node.args` and the persisted arguments are not changed.
- Every name that resolves is recorded in `<state_dir>/resolved-relays.json` with the time. A name that does not resolve uses its recorded addresses, which do not expire, and a name with none stays a name. The start goes ahead in every case.
- `watchdog.log` has one line per name with its addresses and how long the lookup took, or the reason it failed and which fallback was used.

#### Peer watch

A node can run with no established peers and not exit, for instance after the machine wakes from sleep with a ledger state judged too old. With `node.peer_watch` present in the config, the watchdog restarts a node that has had no established peers for a sustained period while the machine can reach a bootstrap relay. An absent section turns the watch off.

- **Metrics.** Every `metrics_interval_ms` (default 60 s) the watchdog reads `http://127.0.0.1:<node.metrics_port>/metrics` and takes `cardano_node_metrics_peerSelection_EstablishedPeers_int`. The generator sets the port per network in the node configuration (mainnet 12831, mainnet-flight 12832, preprod 12833, preview 12834) and passes the same value as `node.metrics_port`. The reply is used only if `cardano_node_metrics_node_start_time_int` is within 60 s of the time the watchdog started the node; a missing reply, a missing or foreign start time, or an unparseable body is unknown, is logged once per node process, and is never read as zero peers.
- **Trigger.** The count stays at zero on every reading for `no_peers_ms` (default 20 minutes), counted from `chainDbReady` and restarted after a detected wake. The node's own `BootstrapPeersCriticalTimeoutError` line (`OutboundGovernorCriticalFailure`) on its output goes straight to the reachability test without that wait.
- **Reachability.** Before restarting, the watchdog resolves the bootstrap relay names of the topology file named by `--topology` afresh and opens a TCP connection to each address within `reachability_timeout_ms` (default 5 s). If one connects, the node is restarted. If none does, the machine is taken for offline: nothing is restarted, the reason is logged, and the test repeats every `reachability_recheck_ms` (default 5 minutes) while the count stays at zero.
- **Action.** The verdict emits `node_no_peers`, stops the wallet and the node (the node within `node.stop_timeout_secs`) and starts both again after `node.crash_restart_delay_ms`. The restart is not a crash and does not count towards the node's crash limits.
- **Cap.** After `max_restarts` (default 2) in any `restart_window_ms` (default 6 hours, a sliding window) the watchdog emits `node_no_peers` with `will_restart: false` and leaves the node running. Each restart in the window doubles `no_peers_ms` for the next node process. A node restart or a retry the user asks for clears the count.

### cardano-wallet

The watchdog **does restart** the wallet automatically. The supervisor loop (`'supervisor` in `supervisor.rs`) has two phases:

**Phase 1 — pre-ready**: starts wallet, races `wait_for_port(api_port)` against `wallet.wait()`. If the wallet exits before the port opens, it increments `attempt` and restarts after `restart_delay_ms` (default 1 s).

**Phase 2 — post-ready**: wallet is serving. Waits for the wallet to exit. On exit, restarts with the same circuit-breaker logic.

**Circuit breaker**: after `max_restart_attempts` (default 10) cumulative failures, the watchdog emits `wallet_unrecoverable` and breaks out of the supervisor loop, triggering a full node shutdown.

**Environment**: the wallet inherits the watchdog's environment. Variables in `wallet.env` are set on top of it, on every platform; only the launcher configuration of an experimental network sets any.

**Health check**: when `wallet.health` is present in the config, the watchdog asks a ready wallet for `GET /v2/network/information` on a new connection every `probe_interval_ms` (default 15 s) and restarts a wallet whose process is alive but whose API has stopped answering. Any HTTP status counts as an answer. A wallet with `tls_dir` set is probed over mutual TLS with the generated client certificate; a certificate failure turns the check off for that wallet process instead of restarting it. The check acts after `failure_threshold` (default 4) consecutive failed probes of any kind. Before the wallet's first answer, timeouts are ignored, because the first request waits for the wallet's first connection to the node, and refused connections count; a wallet that has not answered after `startup_grace_ms` (default 5 minutes) is also acted on. The verdict emits `wallet_unresponsive`, stops the wallet with `wallet.health.stop_timeout_secs` (default 15 s) and starts a new one on the same port. Restarts for no response are counted apart from crashes, on a sliding window: at most `max_restarts` (default 5) in any `restart_window_ms` (default one hour). The next verdict leaves the wallet stopped with `wallet_unrecoverable`, and each restart in the window doubles `failure_threshold` for the next wallet. A restart or retry requested by the user clears the count. An absent `wallet.health` section turns the check off.

Requested stops (quit, restarts the user asks for, Mithril, update install) wait `wallet.stop_timeout_secs` (default 60 s) for the wallet to exit after its stdin closes, then kill it. A restart for no response and the stop that follows a node exit, which precedes an automatic restart, wait `wallet.health.stop_timeout_secs` (default 15 s). Every stop writes the wallet's exit code to `watchdog.log`.

The exit info (`code`, `signal`) and the phase (`"pre_ready"` / `"post_ready"`) are included in the `wallet_exited` event so Daedalus can show a meaningful error.

---

## Log rotation

Both `node_log_file` and `wallet_log_file` are written by the watchdog using [`file-rotate`](https://crates.io/crates/file-rotate) (v0.8). Logs rotate at **5 MB** and keep up to **4 rotated files** alongside the current file:

```
node.log          ← current (actively written)
node.log.1        ← most recent rotation
node.log.2
node.log.3
node.log.4        ← oldest (deleted when a 5th would be created)
```

Both stdout and stderr of each child process are written to the same rotating file. The two reader tasks share one `Arc<Mutex<FileRotate<AppendCount>>>` so their writes are serialised without races.

Rotated file names are matched by the regexes in `source/main/config.ts`:
- `ALLOWED_NODE_LOGS`: `/^node\.log\.\d+$/`
- `ALLOWED_WALLET_LOGS`: `/^cardano-wallet\.log\.\d+$/`

---

## IPC protocol

Communication is newline-delimited JSON on stdin/stdout of the watchdog process.

### Daedalus → watchdog (stdin)

| JSON | Meaning |
|------|---------|
| `{"cmd":"stop"}` | Initiate graceful shutdown |
| `{"cmd":"start_node"}` | Start cardano-node/wallet without Mithril (after user declines bootstrap) |
| `{"cmd":"start_mithril", "force": bool}` | Begin Mithril lifecycle; `force: true` skips behind-ness check |
| `{"cmd":"cancel_mithril"}` | SIGKILL the in-flight mithril-client or snapshot-converter; clean up staging |
| `{"cmd":"probe_mithril"}` | Run behind-ness probe asynchronously; emits `mithril_significantly_behind` or `mithril_not_needed` |
| stdin EOF | Treated as `stop` |

`handle.stop()` in `CardanoWatchdog.ts` writes the stop command and then calls `proc.stdin?.end()` to close stdin so the Rust async reader sees EOF and unblocks.

`probe_mithril` is accepted during socket-wait and while node/wallet are running. Probe errors are swallowed as warnings — no event is emitted on failure.

### Watchdog → Daedalus (stdout)

All events have an `"event"` discriminant field (snake_case):

| Event | Payload | Meaning |
|-------|---------|---------|
| `watchdog_started` | `pid` | Watchdog process is running |
| `chain_status` | `has_chain: bool` | Emitted on startup; if `false`, watchdog waits for `start_node` or `start_mithril` |
| `node_started` | `pid`, `started_at_unix_ms` | cardano-node spawned |
| `node_socket_ready` | `waited_ms` | `chainDbReady` received from node log parser; wallet is about to start |
| `wallet_started` | `pid`, `started_at_unix_ms` | cardano-wallet spawned |
| `wallet_ready` | `port`, `waited_ms` | Wallet API is accepting connections → promise resolves |
| `wallet_exited` | `code`, `signal`, `phase` | Wallet process exited (`phase`: `pre_ready` or `post_ready`) |
| `wallet_restarting` | `attempt`, `last_exit_code`, `last_exit_signal` | Watchdog is restarting the wallet |
| `wallet_unresponsive` | `failed_probes`, `unresponsive_ms`, `answered_once`, `last_error`, `restart_attempt`, `will_restart` | The wallet process is alive but its API stopped answering; the watchdog stops it, and starts a new one when `will_restart` |
| `wallet_unrecoverable` | `attempt` | Circuit breaker tripped; node shutdown follows |
| `node_force_killed` | — | Node didn't exit within 30 s; was SIGKILLed |
| `node_shutdown_ms` | `ms`, `force_killed` | Time taken from shutdown-pipe close to node exit |
| `node_no_peers` | `no_peers_ms`, `trigger`, `reachable_relay`, `restart_attempt`, `will_restart` | The node had no established peers while a bootstrap relay was reachable; `trigger` is `metrics` or `log`. The watchdog restarts it when `will_restart` |
| `node_exited` | `code`, `signal` | cardano-node exited |
| `node_block_sync_progress` | `kind`, `progress` | Block replay / ledger validation progress (see below) |
| `mithril_status` | `phase: string` | Mithril lifecycle phase: `preparing`, `downloading`, `verifying`, `converting`, `installing`, `finalizing`, `completed` |
| `mithril_progress` | `files_downloaded`, `files_total`, `bytes_downloaded`, `bytes_total`, `seconds_elapsed`, `step_num`, `total_steps` | Download progress; rate-limited to one event per 500 ms |
| `mithril_not_needed` | `local_immutable_count`, `latest_certified_immutable` | Behind-ness probe result: gap < threshold |
| `mithril_significantly_behind` | `local_immutable_count`, `latest_certified_immutable` | Behind-ness probe result: gap ≥ threshold |
| `mithril_error` | `code: string`, `message: string` | Fatal Mithril error |
| `stopped` | — | Watchdog is done; process is about to exit |
| `error` | `message` | Fatal error during startup |

Watchdog **stderr** is plain text (tracing log lines); Daedalus logs it at INFO level but does not parse it.

---

## Block sync progress

During the initial chain sync, cardano-node emits log lines like:

```
Replayed block Progress:  0.01%
Validating chunk Progress: 99.96%
Pushing ledger state Progress: 50.00%
```

The watchdog parses these directly from the node's stdout/stderr stream inside `pipe_to_log` (no file read or `tail` involved) and emits `node_block_sync_progress` events in real time:

```json
{ "event": "node_block_sync_progress", "kind": "replayedBlock", "progress": 0.01 }
```

`kind` is one of `"replayedBlock"`, `"validatingChunk"`, `"pushingLedger"`, matching the `BlockSyncType` enum on the TypeScript side. Both `"Validating chunk"` and `"Validated chunk"` map to `"validatingChunk"`.

`CardanoWatchdog.ts` updates `WatchdogHandle.blockSyncProgress` in-place on each event. The existing `getCachedCardanoStatus` poll (every ~2 s) carries the latest snapshot to the renderer via `CardanoNode.status → NetworkStatusStore.blockSyncProgress → SyncingProgress` component.

> **Do not** add a separate push channel for block sync progress. The poll path is sufficient — the UI shows a percentage bar, not a live ticker.

---

## Graceful node shutdown

The watchdog uses an anonymous pipe (`ShutdownPipe`) to signal cardano-node to exit:

- **Unix**: the read end is duped to fd 3 in the child via `pre_exec` + `dup2`. cardano-node is started with `--shutdown-ipc 3`. When the watchdog closes the write end, fd 3 sees EOF and cardano-node shuts down gracefully.
- **Windows**: the read handle is bound as child stdin (`Command::stdin(stdio)`). cardano-node is started with `--shutdown-ipc 0` (fd 0 = stdin). Closing the write handle from the parent sends EOF to the node's stdin, triggering shutdown.

After closing the write end the watchdog waits up to 30 s for node to exit. If it doesn't, it force-kills by PID and emits `node_force_killed`.

---

## How event data reaches the Daedalus frontend

```
watchdog stdout events
  ↓
CardanoWatchdog.ts (readline, updates WatchdogHandle fields in-place)
  ↓
WatchdogHandle stored as CardanoNode._node
  ↓
CardanoNode.status getter (assembles CardanoStatus from _node fields + _status)
  ↓
getCachedCardanoStatusChannel IPC (polled by renderer every ~2 s)
  ↓
NetworkStatusStore._requestCardanoStatus → Object.assign(this, status)
  ↓
DaedalusDiagnostics / SyncingProgress components (read observables from NetworkStatusStore)
```

### Fields surfaced from WatchdogHandle

| Handle field | CardanoStatus key | Consumer |
|---|---|---|
| `pid` | `cardanoNodePID` | Diagnostics |
| `wpid` | `cardanoWalletPID` | Diagnostics |
| `watchdogPid` | `watchdogPid` | Diagnostics (when > 0) |
| `nodeStartedAt` | `cardanoNodeStartedAt` | Diagnostics |
| `walletStartedAt` | `cardanoWalletStartedAt` | Diagnostics |
| `walletRestartCount` | `cardanoWalletRestartCount` | Diagnostics |
| `nodeForceKilled` | `nodeForceKilled` | Diagnostics |
| `lastWalletExitCode` | `lastWalletExitCode` | Diagnostics |
| `lastWalletExitSignal` | `lastWalletExitSignal` | Diagnostics |
| `nodeSocketWaitMs` | `nodeSocketWaitMs` | Diagnostics |
| `walletReadyWaitMs` | `walletReadyWaitMs` | Diagnostics |
| `blockSyncProgress` | `blockSyncProgress` | SyncingProgress component |

`watchdogPid` is available as soon as `watchdog_started` fires, which happens before `wallet_ready` (i.e., before the `startWatchdog()` promise resolves). So `CardanoNode._node` always has a non-zero `watchdogPid` by the time it is set.

`blockSyncProgress` defaults to `{ replayedBlock: 0, validatingChunk: 0, pushingLedger: 0 }` when `_node` is null, so `Object.assign` never clobbers the renderer observable with `undefined`.

---

## Shutdown sequence

**Controlled shutdown** (`Daedalus → stop`):
1. `CardanoNode.stop()` calls `handle.stop(timeoutSeconds)`.
2. `handle.stop()` writes `{"cmd":"stop"}` to stdin, then closes stdin (EOF).
3. Watchdog receives stop command (or EOF); stops the wallet gracefully (SIGTERM / CTRL_BREAK_EVENT, 10 s timeout).
4. Closes the node shutdown pipe → node receives EOF → graceful exit.
5. Waits up to 30 s; force-kills if needed.
6. Emits `node_shutdown_ms`, `stopped`; process exits.
7. `handle.stop()` promise resolves on `proc.once('exit')`.

**Wallet unrecoverable** (circuit breaker):
1. Watchdog emits `wallet_unrecoverable`, breaks out of supervisor loop.
2. Watchdog shuts down node (same as above).
3. Watchdog process exits.
4. `proc.on('exit')` fires in `CardanoWatchdog.ts` → promise rejects (deferred from `wallet_unrecoverable`).
5. `CardanoNode.ts` `.catch()` → `_handleCardanoNodeError()` → `restart()`.

The rejection is **deferred to process exit** (not fired immediately on `wallet_unrecoverable`) so that the new watchdog never races the old cardano-node for the chain database lock file.

---

## Platform notes

| Concern | Unix | Windows |
|---------|------|---------|
| Node startup gate | `chainDbReady` from log parser | `chainDbReady` from log parser (Named Pipe not a filesystem entry) |
| Node socket path | `<state_dir>/cardano-node.socket` | `\\.\pipe\cardano-node.socket` |
| Stale socket cleanup | `tokio::fs::remove_file` at startup | No-op (Named Pipes are not files) |
| Graceful node stop | Close fd → EOF on fd 3 | Close HANDLE → EOF on fd 0 (stdin) |
| Wallet/node signal | SIGTERM | `GenerateConsoleCtrlEvent(CTRL_BREAK_EVENT)` |
| Process group | Default | `CREATE_NEW_PROCESS_GROUP` (so CTRL_BREAK targets only that process) |
| Log rotation | `file-rotate` 0.8, cross-platform | Same |
| Topology names | Left to the node | Resolved by the watchdog before each node start (`node.resolve_topology`) |

---

## Mithril sync

The watchdog owns the entire Mithril snapshot sync lifecycle. TypeScript only triggers it and displays events.

### Startup flow

On startup the watchdog emits `chain_status` before doing anything else. If `has_chain` is `false`, the supervisor waits for a `start_node` or `start_mithril` command instead of immediately spawning node/wallet. This gives the UI time to show the bootstrap decision dialog.

### Behind-ness probe

The probe runs `mithril-client cardano-db snapshot show latest --json` and compares the `beacon.immutable_file_number` field against the highest numeric prefix found among files in the chain's `immutable/` directory. The comparison is done in Rust; no TypeScript touches the result.

The probe is triggered two ways:
1. **Implicitly** by `start_mithril` — if the gap is below `behind_threshold` (default 20 chunks), the pipeline stops and emits `mithril_not_needed`.
2. **Explicitly** by `probe_mithril` — the probe runs asynchronously; result is `mithril_significantly_behind` (gap ≥ threshold) or `mithril_not_needed` (gap < threshold). Probe errors are logged as warnings and no event is emitted.

### Mithril status phases

| Phase | When |
|-------|------|
| `preparing` | Probe passed; staging directory being set up |
| `downloading` | First `mithril-client` progress event with `files_total > 0` received |
| `verifying` | Ledger step of the download (no `files_total`) |
| `converting` | `snapshot-converter` is running |
| `installing` | Staged files being moved into the chain directory |
| `finalizing` | Install complete; node/wallet about to start |
| `completed` | Wallet API is ready after Mithril-boosted startup |

### Cancellation

`cancel_mithril` sends SIGKILL directly to the in-flight `mithril-client` or `snapshot-converter` process. Graceful termination is not needed — these processes hold no locks requiring orderly release, and the watchdog cleans up the staging directory regardless of how they exit.

### Install modes

- **Bootstrap** (no local chain): removes old chain directory, renames staged `db/` to chain path.
- **Partial sync** (local chain exists, gap ≥ 1): moves new immutable files into existing chain directory; replaces `ledger/` and `lsm/` directories.
- **Ledger-only** (local chain at or ahead of certified tip): passes `--start <certified> --end <certified>`; only ledger state is downloaded; existing immutables are untouched.

### TypeScript relay

`CardanoWatchdog.ts` handles all Mithril events in its readline switch and calls callbacks on `WatchdogHandle`. `MithrilController.ts` is a pure event relay — it routes callbacks to either the bootstrap IPC channel or the partial sync IPC channel depending on startup mode. All Mithril orchestration (process management, staging, marker file) lives in Rust.

---

## Key source files

| File | Purpose |
|------|---------|
| `watchdog/src/main.rs` | Entry point: reads config from first stdin line, spawns command reader task, calls `supervisor::run()` |
| `watchdog/src/supervisor.rs` | All supervisor logic: spawn, monitor, restart, shutdown, log rotation, block sync parsing, Mithril command routing |
| `watchdog/src/mithril.rs` | Full Mithril lifecycle: probe, download, install, cancellation |
| `watchdog/src/protocol.rs` | `Event` and `Command` serde types; `emit()` helper |
| `watchdog/src/topology.rs` | Resolves the names in the node's topology and writes the copy the node is started with |
| `watchdog/src/config.rs` | `WatchdogConfig` / `NodeConfig` / `WalletConfig` / `MithrilConfig` serde types |
| `source/main/cardano/CardanoWatchdog.ts` | TypeScript wrapper: builds args, spawns watchdog, parses events, exposes `WatchdogHandle` |
| `source/main/cardano/CardanoNode.ts` | State machine that owns `WatchdogHandle`; surfaces status via IPC |
| `source/main/mithril/MithrilController.ts` | Pure event relay: routes watchdog Mithril callbacks to renderer IPC channels |
| `source/main/ipc/mithrilBootstrapChannel.ts` | Bootstrap decision flow IPC channel |
| `source/common/types/cardano-node.types.ts` | `CardanoStatus` and `BlockSyncProgress` types (shared between main and renderer) |
| `source/renderer/app/stores/NetworkStatusStore.ts` | Polls `getCachedCardanoStatus` and stores results as MobX observables |
| `source/renderer/app/components/status/DaedalusDiagnostics.tsx` | Renders watchdog/node/wallet diagnostics rows |
| `source/renderer/app/components/loading/syncing-connecting/SyncingProgress/` | Renders block sync progress bar using `blockSyncProgress` observable |
