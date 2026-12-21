use serde::{Deserialize, Serialize};
use std::sync::OnceLock;

static EVENT_TX: OnceLock<tokio::sync::mpsc::UnboundedSender<String>> = OnceLock::new();

pub fn init_event_sink(tx: tokio::sync::mpsc::UnboundedSender<String>) {
    EVENT_TX.set(tx).ok();
}

#[derive(Debug, Deserialize)]
#[serde(tag = "cmd", rename_all = "snake_case")]
pub enum Command {
    Stop,
    /// Start cardano-node from genesis (user chose normal sync after chain_status empty prompt).
    StartNode,
    StartMithril {
        /// Skip the "not needed" immutable-count probe. Set by TypeScript when
        /// the user explicitly requests sync during ledger replay, where the probe
        /// is misleading (files exist but ledger state is at genesis).
        #[serde(default)]
        force: bool,
        /// When true, wipe the chain directory before downloading so the result
        /// is a full bootstrap rather than an incremental partial sync.
        #[serde(default)]
        wipe_chain: bool,
    },
    CancelMithril,
    /// Reuse the verified download after snapshot conversion failed.
    ReplayMithrilLedger,
    /// Run the behind-ness probe without starting a download. Emits
    /// `MithrilSignificantlyBehind` or `MithrilNotNeeded` with the result.
    ProbeMithril,
    /// Validate a candidate chain-storage directory. Emits `ChainDirValidation`.
    ValidateChainDir {
        path: String,
        default_chain_path: String,
        required_space_bytes: u64,
    },
    /// Gracefully stop the node (and wallet) then restart both. A user
    /// restart is not a crash: it clears the node's and the wallet's crash
    /// counts. After `node_unrecoverable` or `wallet_unrecoverable` it is the
    /// retry.
    RestartNode,
    /// Stop and restart cardano-wallet without touching cardano-node. A user
    /// restart is not a crash: it resets the wallet's consecutive-failure
    /// count and clears its crash window, so the limits are not consumed.
    /// After `wallet_unrecoverable` it is the retry.
    RestartWallet,
    /// Override the chain-storage directory used by cardano-node and Mithril.
    /// None resets to the built-in default from daedalus-config.json.
    /// Takes effect after a node restart (which is triggered automatically).
    SetChainPath {
        path: Option<String>,
    },
    /// Replace the extra args appended to cardano-node's argument list.
    /// An empty vec clears any previously set args.
    /// Takes effect after a node restart (which is triggered automatically).
    SetNodeExtraArgs {
        args: Vec<String>,
    },
    /// Set extra flags appended to Electron's argv on the next spawn.
    /// Persisted to watchdog-state.json; takes effect on next Daedalus start.
    SetElectronFlags {
        flags: Vec<String>,
    },
    /// Response to `migrate_state_request`. Carries values from the Electron-store
    /// that predate watchdog-state.json so the watchdog can seed its state file
    /// on the first launch after an upgrade.
    MigrateState {
        chain_path: Option<String>,
        #[serde(default)]
        electron_flags: Vec<String>,
        #[serde(default)]
        node_extra_args: Vec<String>,
    },
    /// Stop cardano-wallet and cardano-node, start the update installer at
    /// `path` with `args` once both have exited, then exit. Electron sends it
    /// after verifying the installer. Reported with `update_installer_launched`
    /// or `update_installer_failed`, after `stopped`.
    InstallUpdate {
        path: String,
        #[serde(default)]
        args: Vec<String>,
    },
    /// Back up and repair the wallet databases reported in `wallet_db_damaged`.
    /// The watchdog stops cardano-wallet if it is running, and repairs them
    /// before it starts the wallet again, reporting `wallet_db_repair`.
    RepairWalletDatabases,
}

/// Which log signature identified the damage.
#[derive(Debug, Clone, Copy, PartialEq, Eq, Serialize)]
#[serde(rename_all = "snake_case")]
pub enum ChainDamageKind {
    /// The node rejects a canonical block with `BadInputsUTxO` from several peers.
    NodeRejectsCanonicalBlock,
    /// The node cannot open its ledger because the ledger point is missing from
    /// the ImmutableDB.
    LedgerPointMissing,
    /// The wallet is given a chain that does not continue from its checkpoint.
    WalletChainDiscontinuity,
    /// A file of the ImmutableDB is missing or cut short, and the node failed
    /// when it read it.
    ImmutableFileMissing,
}

impl ChainDamageKind {
    /// The name used on the wire and in `watchdog.log`.
    pub fn as_str(self) -> &'static str {
        match self {
            ChainDamageKind::NodeRejectsCanonicalBlock => "node_rejects_canonical_block",
            ChainDamageKind::LedgerPointMissing => "ledger_point_missing",
            ChainDamageKind::WalletChainDiscontinuity => "wallet_chain_discontinuity",
            ChainDamageKind::ImmutableFileMissing => "immutable_file_missing",
        }
    }
}

#[derive(Debug, Serialize)]
#[serde(tag = "event", rename_all = "snake_case")]
pub enum Event {
    WatchdogStarted {
        pid: u32,
        node_extra_args: Vec<String>,
        /// Whether the configuration has a Mithril block. Without one the
        /// watchdog runs no Mithril sync, so the UI offers none.
        mithril: bool,
    },
    NodeStarted {
        pid: u32,
        started_at_unix_ms: u64,
    },
    NodeSocketReady {
        waited_ms: u64,
    },
    NodeShutdownMs {
        ms: u64,
        force_killed: bool,
    },
    WalletStarted {
        pid: u32,
        started_at_unix_ms: u64,
    },
    WalletReady {
        port: u16,
        waited_ms: u64,
    },
    WalletExited {
        code: Option<i32>,
        signal: Option<String>,
        phase: String,
    },
    WalletRestarting {
        attempt: u32,
        last_exit_code: Option<i32>,
        last_exit_signal: Option<String>,
    },
    WalletUnrecoverable {
        attempt: u32,
    },
    /// The wallet's process is alive but its API has stopped answering. The
    /// watchdog stops the wallet; it starts a new one when `will_restart`,
    /// and otherwise follows with `wallet_unrecoverable`.
    WalletUnresponsive {
        /// Consecutive failed probes at the verdict; 0 if the startup grace
        /// expired without an answer.
        failed_probes: u32,
        /// Milliseconds since the last answer, or since the wallet became
        /// ready if it never answered.
        unresponsive_ms: u64,
        /// Whether this wallet process ever answered a probe.
        answered_once: bool,
        last_error: String,
        /// Restarts for no response in the window, this one included.
        restart_attempt: u32,
        will_restart: bool,
    },
    /// The node has had no established peers while a bootstrap relay is
    /// reachable. The watchdog stops the wallet and the node and starts the
    /// node again when `will_restart`; otherwise it leaves the node running.
    NodeNoPeers {
        /// How long the count had been zero, in milliseconds; 0 when the node
        /// reported its own bootstrap timeout.
        no_peers_ms: u64,
        /// `metrics` or `log`.
        trigger: String,
        /// The relay the reachability test connected to.
        reachable_relay: String,
        /// Restarts for no peers in the window, this one included.
        restart_attempt: u32,
        will_restart: bool,
    },
    NodeExited {
        code: Option<i32>,
        signal: Option<String>,
    },
    /// Block-replay / ledger-validation progress parsed from cardano-node stdout.
    /// `kind` is one of: "replayedBlock", "validatingChunk", "pushingLedger"
    NodeBlockSyncProgress {
        kind: String,
        progress: f64,
    },
    /// ChainDB startup phase parsed from cardano-node stdout.
    /// `phase` is one of: "openingChainDb", "openingImmutableDb", "openedImmutableDb",
    /// "openingVolatileDb", "openedVolatileDb", "openingLedgerDb",
    /// "replayingLedger", "openedLedgerDb", "chainDbReady"
    NodeStartupStatus {
        phase: String,
    },
    Stopped,
    #[allow(dead_code)]
    Error {
        message: String,
    },
    /// A step of a Mithril pipeline. `rebuild` is true when the pipeline is a
    /// rebuild, asked for with `wipe_chain` or forced by one that did not
    /// finish, so a `completed` that carries it means the chain was replaced.
    MithrilStatus {
        phase: String,
        rebuild: bool,
    },
    MithrilProgress {
        files_downloaded: u64,
        files_total: u64,
        bytes_downloaded: u64,
        bytes_total: u64,
        seconds_elapsed: f64,
        step_num: u32,
        total_steps: u32,
        /// "snapshot" for step 1 (file download), "ledger" for step 2+ (verification).
        phase: String,
    },
    MithrilNotNeeded {
        local_immutable_count: u64,
        latest_certified_immutable: u64,
    },
    /// Emitted in response to `probe_mithril` when the node IS significantly
    /// behind the certified tip (gap ≥ behind_threshold).
    MithrilSignificantlyBehind {
        local_immutable_count: u64,
        latest_certified_immutable: u64,
    },
    /// A Mithril pipeline failed or refused to run. `rebuild` is true when
    /// that pipeline was a rebuild, asked for with `wipe_chain` or continuing
    /// one that did not finish, so a retry repeats the rebuild.
    MithrilError {
        code: String,
        message: String,
        rebuild: bool,
    },
    /// A Mithril download has made no progress for a while and the
    /// aggregator cannot be reached (`waiting` true), or it no longer waits
    /// (`waiting` false): its progress grew, the aggregator can be reached,
    /// or the download ended. mithril-client resumes by itself.
    MithrilWaitingForNetwork {
        waiting: bool,
    },
    /// Emitted once on startup if watchdog-state.json is absent, before chain_status.
    /// Electron should respond with a `migrate_state` command carrying any persisted
    /// overrides from the old electron-store (custom chain path, RTS flags, etc.).
    MigrateStateRequest,
    /// Emitted once on startup. When `has_chain` is false the supervisor waits
    /// for a `start_node` or `start_mithril` command before doing anything.
    /// `rebuild_pending` is true when that wait follows a rebuild that began
    /// deleting the chain directory and installed nothing, in this session or
    /// an earlier one, and `install_pending` when it follows an install that
    /// began changing the database and did not finish. Either way the
    /// directory is the one in use, and a `start_mithril` then rebuilds it.
    ChainStatus {
        has_chain: bool,
        rebuild_pending: bool,
        install_pending: bool,
    },
    /// Result of a `validate_chain_dir` command.
    ChainDirValidation {
        is_valid: bool,
        /// Path to store in settings. Absent means reset to the managed default.
        #[serde(skip_serializing_if = "Option::is_none")]
        path: Option<String>,
        #[serde(skip_serializing_if = "Option::is_none")]
        resolved_path: Option<String>,
        #[serde(skip_serializing_if = "Option::is_none")]
        reason: Option<String>,
        #[serde(skip_serializing_if = "Option::is_none")]
        available_space_bytes: Option<u64>,
        required_space_bytes: u64,
    },
    ElectronStarted {
        pid: u32,
    },
    #[allow(dead_code)]
    ElectronExited {
        code: Option<i32>,
        signal: Option<String>,
    },
    /// Emitted when watchdog has saved new electron_flags to watchdog-state.json.
    /// The Electron process should call app.quit(); on the next Daedalus start
    /// the flags will be applied automatically.
    ElectronRestarting,
    /// A second launch of Daedalus for this cluster found this instance
    /// running. Electron should restore, show and focus its main window.
    ActivateWindow,
    /// watchdog-state.json has been written from a `migrate_state` reply.
    /// Electron may now delete the electron-store keys it migrated. Until this
    /// event it keeps them, so a migration that did not complete is retried on
    /// the next launch.
    MigrateStateSaved,
    /// Progress of a backend stop. Emitted when the watchdog starts stopping
    /// cardano-wallet or cardano-node and then once a second until that process
    /// has exited. `stage` is "stopping_wallet" or "stopping_node";
    /// `elapsed_ms` counts from the start of the stage; `timeout_ms` is how
    /// long the watchdog waits in this stage before killing the process.
    BackendStopProgress {
        stage: String,
        elapsed_ms: u64,
        timeout_ms: u64,
    },
    /// cardano-node exited unexpectedly too often and is not restarted on its
    /// own. The watchdog keeps running and waits for `restart_node` (or
    /// `start_node`) to try again, or `stop`.
    NodeUnrecoverable {
        crashes: u32,
    },
    /// The node or wallet output shows that the local chain database has a hole,
    /// or the check before a node start found that the node would stop on a
    /// missing ledger point. `slot` is the slot named by the evidence (the
    /// rejected block, the missing ledger point, or the first block after the
    /// gap). `last_good_slot` is the wallet's last slot before the gap and is
    /// set only for `wallet_chain_discontinuity`. `node_held` is true when the
    /// damage was found before the node started: the watchdog does not start
    /// it, and waits for a Mithril sync, a retry or a stop. `chunk` and `file`
    /// name the ImmutableDB file and are set only for `immutable_file_missing`;
    /// the node was stopped before the event, so `node_held` is true.
    ChainDamage {
        kind: ChainDamageKind,
        slot: Option<u64>,
        last_good_slot: Option<u64>,
        #[serde(skip_serializing_if = "Option::is_none")]
        chunk: Option<u64>,
        #[serde(skip_serializing_if = "Option::is_none")]
        file: Option<String>,
        node_held: bool,
    },
    /// cardano-node has written nothing on either output stream for
    /// `silent_secs` while it starts, before `chainDbReady`. Emitted once per
    /// silence; output that arrives after it emits `node_output_resumed`.
    NodeSilent {
        silent_secs: u64,
    },
    /// cardano-node wrote output again after a `node_silent`.
    NodeOutputResumed,
    /// The update installer requested with `install_update` was started.
    UpdateInstallerLaunched {
        pid: u32,
    },
    /// The update installer requested with `install_update` was not started.
    UpdateInstallerFailed {
        message: String,
    },
    /// The check before a start of cardano-wallet found wallet databases that
    /// an older cardano-wallet changed, so that this one cannot open them.
    /// `files` are their names in the wallet's database directory. The wallet
    /// is started as usual; `repair_wallet_databases` repairs them.
    WalletDbDamaged {
        files: Vec<String>,
    },
    /// What `repair_wallet_databases` did to each file, emitted before
    /// cardano-wallet starts again. `backup_dir` is the folder that holds the
    /// copies made before any change; it is absent when nothing needed one.
    WalletDbRepair {
        backup_dir: Option<String>,
        results: Vec<WalletDbRepairResult>,
    },
}

/// What the repair did to one wallet database.
#[derive(Debug, Clone, Copy, PartialEq, Eq, Serialize)]
#[serde(rename_all = "snake_case")]
pub enum WalletDbRepairOutcome {
    /// The dropped columns were added back.
    Repaired,
    /// The file is not in the state the repair is for, and was not changed.
    Refused,
    /// The file could not be backed up, and was not changed.
    BackupFailed,
    /// The repair did not complete, and the file was not changed.
    RepairFailed,
}

impl WalletDbRepairOutcome {
    /// The name used on the wire and in `watchdog.log`.
    pub fn as_str(self) -> &'static str {
        match self {
            WalletDbRepairOutcome::Repaired => "repaired",
            WalletDbRepairOutcome::Refused => "refused",
            WalletDbRepairOutcome::BackupFailed => "backup_failed",
            WalletDbRepairOutcome::RepairFailed => "repair_failed",
        }
    }
}

/// The repair's result for one file of `wallet_db_repair`. `detail` names the
/// columns added, or says why the file was refused or what failed.
#[derive(Debug, Clone, PartialEq, Eq, Serialize)]
pub struct WalletDbRepairResult {
    pub file: String,
    pub outcome: WalletDbRepairOutcome,
    pub detail: String,
}

/// Payload sent through the Electron restart channel when SetElectronFlags fires.
/// Carries everything the Electron manager needs to re-emit startup state to the
/// newly-spawned Electron process.
pub struct ElectronRestartPayload {
    pub flags: Vec<String>,
    pub wallet_port: Option<u16>,
    pub node_extra_args: Vec<String>,
    /// Current node startup phase to re-emit after Electron reconnects.
    /// None when node has not started yet or when startup is already complete.
    pub startup_phase: Option<String>,
}

pub fn emit(event: &Event) {
    if let Ok(line) = serde_json::to_string(event) {
        if let Some(tx) = EVENT_TX.get() {
            // Parent mode: drain task in main.rs writes to Electron's stdin.
            let _ = tx.send(line);
        } else {
            // Standalone mode: write directly to our own stdout.
            // STDOUT_GONE: sticky flag set once the parent has closed our stdout.
            // From then on events are silently dropped. We must NOT process::exit()
            // here: that would skip Drop handlers (kill_on_drop on node/wallet/mithril
            // children) and orphan them. A dead parent also closes our stdin, and the
            // stdin reader in main.rs turns EOF into Command::Stop — the orderly path
            // that stops the wallet and node before the runtime is torn down.
            use std::io::{ErrorKind, Write};
            use std::sync::atomic::{AtomicBool, Ordering};
            static STDOUT_GONE: AtomicBool = AtomicBool::new(false);
            if STDOUT_GONE.load(Ordering::Relaxed) {
                return;
            }
            let stdout = std::io::stdout();
            let mut lock = stdout.lock();
            let write_err = writeln!(lock, "{line}").and_then(|_| lock.flush()).err();
            if let Some(e) = write_err {
                if e.kind() == ErrorKind::BrokenPipe {
                    STDOUT_GONE.store(true, Ordering::Relaxed);
                }
            }
        }
    }
}

#[cfg(test)]
mod tests {
    use super::*;

    fn to_json(ev: &Event) -> serde_json::Value {
        serde_json::to_value(ev).unwrap()
    }

    #[test]
    fn watchdog_started() {
        let j = to_json(&Event::WatchdogStarted {
            pid: 1234,
            node_extra_args: vec![],
            mithril: false,
        });
        assert_eq!(j["event"], "watchdog_started");
        assert_eq!(j["pid"], 1234);
        assert_eq!(j["mithril"], false);
    }

    #[test]
    fn node_started() {
        let j = to_json(&Event::NodeStarted {
            pid: 42,
            started_at_unix_ms: 1000,
        });
        assert_eq!(j["event"], "node_started");
        assert_eq!(j["pid"], 42);
        assert_eq!(j["started_at_unix_ms"], 1000);
    }

    #[test]
    fn node_socket_ready() {
        let j = to_json(&Event::NodeSocketReady { waited_ms: 3500 });
        assert_eq!(j["event"], "node_socket_ready");
        assert_eq!(j["waited_ms"], 3500);
    }

    #[test]
    fn node_shutdown_ms() {
        let j = to_json(&Event::NodeShutdownMs {
            ms: 2500,
            force_killed: false,
        });
        assert_eq!(j["event"], "node_shutdown_ms");
        assert_eq!(j["ms"], 2500);
        assert_eq!(j["force_killed"], false);
    }

    #[test]
    fn node_shutdown_ms_force_killed() {
        let j = to_json(&Event::NodeShutdownMs {
            ms: 31000,
            force_killed: true,
        });
        assert_eq!(j["force_killed"], true);
    }

    #[test]
    fn wallet_started() {
        let j = to_json(&Event::WalletStarted {
            pid: 99,
            started_at_unix_ms: 2000,
        });
        assert_eq!(j["event"], "wallet_started");
        assert_eq!(j["pid"], 99);
        assert_eq!(j["started_at_unix_ms"], 2000);
    }

    #[test]
    fn wallet_ready() {
        let j = to_json(&Event::WalletReady {
            port: 8090,
            waited_ms: 1200,
        });
        assert_eq!(j["event"], "wallet_ready");
        assert_eq!(j["port"], 8090);
        assert_eq!(j["waited_ms"], 1200);
    }

    #[test]
    fn wallet_exited_with_code() {
        let j = to_json(&Event::WalletExited {
            code: Some(1),
            signal: None,
            phase: "pre_ready".to_string(),
        });
        assert_eq!(j["event"], "wallet_exited");
        assert_eq!(j["code"], 1);
        assert!(j["signal"].is_null());
        assert_eq!(j["phase"], "pre_ready");
    }

    #[test]
    fn wallet_exited_with_signal() {
        let j = to_json(&Event::WalletExited {
            code: None,
            signal: Some("SIGTERM".into()),
            phase: "post_ready".to_string(),
        });
        assert_eq!(j["event"], "wallet_exited");
        assert!(j["code"].is_null());
        assert_eq!(j["signal"], "SIGTERM");
        assert_eq!(j["phase"], "post_ready");
    }

    #[test]
    fn wallet_restarting() {
        let j = to_json(&Event::WalletRestarting {
            attempt: 3,
            last_exit_code: Some(1),
            last_exit_signal: None,
        });
        assert_eq!(j["event"], "wallet_restarting");
        assert_eq!(j["attempt"], 3);
        assert_eq!(j["last_exit_code"], 1);
        assert!(j["last_exit_signal"].is_null());
    }

    #[test]
    fn wallet_restarting_with_signal() {
        let j = to_json(&Event::WalletRestarting {
            attempt: 2,
            last_exit_code: None,
            last_exit_signal: Some("SIGSEGV".into()),
        });
        assert_eq!(j["last_exit_code"], serde_json::Value::Null);
        assert_eq!(j["last_exit_signal"], "SIGSEGV");
    }

    #[test]
    fn wallet_unrecoverable() {
        let j = to_json(&Event::WalletUnrecoverable { attempt: 10 });
        assert_eq!(j["event"], "wallet_unrecoverable");
        assert_eq!(j["attempt"], 10);
    }

    #[test]
    fn node_no_peers() {
        let j = to_json(&Event::NodeNoPeers {
            no_peers_ms: 1_200_000,
            trigger: "metrics".to_string(),
            reachable_relay: "relay.example (192.0.2.1:3001)".to_string(),
            restart_attempt: 1,
            will_restart: true,
        });
        assert_eq!(j["event"], "node_no_peers");
        assert_eq!(j["no_peers_ms"], 1_200_000);
        assert_eq!(j["trigger"], "metrics");
        assert_eq!(j["reachable_relay"], "relay.example (192.0.2.1:3001)");
        assert_eq!(j["restart_attempt"], 1);
        assert_eq!(j["will_restart"], true);
    }

    #[test]
    fn wallet_unresponsive() {
        let j = to_json(&Event::WalletUnresponsive {
            failed_probes: 4,
            unresponsive_ms: 61_000,
            answered_once: true,
            last_error: "connect: connection refused".to_string(),
            restart_attempt: 2,
            will_restart: false,
        });
        assert_eq!(j["event"], "wallet_unresponsive");
        assert_eq!(j["failed_probes"], 4);
        assert_eq!(j["unresponsive_ms"], 61_000);
        assert_eq!(j["answered_once"], true);
        assert_eq!(j["last_error"], "connect: connection refused");
        assert_eq!(j["restart_attempt"], 2);
        assert_eq!(j["will_restart"], false);
    }

    #[test]
    fn node_exited() {
        let j = to_json(&Event::NodeExited {
            code: Some(0),
            signal: None,
        });
        assert_eq!(j["event"], "node_exited");
        assert_eq!(j["code"], 0);
    }

    #[test]
    fn stopped() {
        let j = to_json(&Event::Stopped);
        assert_eq!(j["event"], "stopped");
    }

    // ── Missing event serialization tests ────────────────────────────────────

    #[test]
    fn node_block_sync_progress() {
        let j = to_json(&Event::NodeBlockSyncProgress {
            kind: "replayedBlock".to_string(),
            progress: 42.5,
        });
        assert_eq!(j["event"], "node_block_sync_progress");
        assert_eq!(j["kind"], "replayedBlock");
        assert!((j["progress"].as_f64().unwrap() - 42.5).abs() < f64::EPSILON);
    }

    #[test]
    fn node_startup_status() {
        let j = to_json(&Event::NodeStartupStatus {
            phase: "openingImmutableDb".to_string(),
        });
        assert_eq!(j["event"], "node_startup_status");
        assert_eq!(j["phase"], "openingImmutableDb");
    }

    #[test]
    fn error_event() {
        let j = to_json(&Event::Error {
            message: "something went wrong".to_string(),
        });
        assert_eq!(j["event"], "error");
        assert_eq!(j["message"], "something went wrong");
    }

    #[test]
    fn mithril_status() {
        for phase in [
            "preparing",
            "downloading",
            "converting",
            "installing",
            "finalizing",
            "completed",
            "cancelled",
        ] {
            let j = to_json(&Event::MithrilStatus {
                phase: phase.to_string(),
                rebuild: false,
            });
            assert_eq!(j["event"], "mithril_status", "phase={phase}");
            assert_eq!(j["phase"], phase, "phase={phase}");
            assert_eq!(j["rebuild"], false, "phase={phase}");
        }
    }

    #[test]
    fn mithril_status_of_a_rebuild() {
        let line = serde_json::to_string(&Event::MithrilStatus {
            phase: "completed".to_string(),
            rebuild: true,
        })
        .unwrap();
        assert_eq!(
            line,
            r#"{"event":"mithril_status","phase":"completed","rebuild":true}"#
        );
    }

    #[test]
    fn mithril_progress() {
        let j = to_json(&Event::MithrilProgress {
            files_downloaded: 10,
            files_total: 100,
            bytes_downloaded: 1024,
            bytes_total: 10240,
            seconds_elapsed: 3.5,
            step_num: 1,
            total_steps: 4,
            phase: "snapshot".to_string(),
        });
        assert_eq!(j["event"], "mithril_progress");
        assert_eq!(j["files_downloaded"], 10);
        assert_eq!(j["files_total"], 100);
        assert_eq!(j["bytes_downloaded"], 1024);
        assert_eq!(j["bytes_total"], 10240);
        assert!((j["seconds_elapsed"].as_f64().unwrap() - 3.5).abs() < f64::EPSILON);
        assert_eq!(j["step_num"], 1);
        assert_eq!(j["total_steps"], 4);
        assert_eq!(j["phase"], "snapshot");
    }

    #[test]
    fn mithril_progress_ledger_phase() {
        let j = to_json(&Event::MithrilProgress {
            files_downloaded: 0,
            files_total: 0,
            bytes_downloaded: 512,
            bytes_total: 2048,
            seconds_elapsed: 1.0,
            step_num: 2,
            total_steps: 4,
            phase: "ledger".to_string(),
        });
        assert_eq!(j["phase"], "ledger");
        assert_eq!(j["step_num"], 2);
    }

    #[test]
    fn mithril_not_needed() {
        let j = to_json(&Event::MithrilNotNeeded {
            local_immutable_count: 5000,
            latest_certified_immutable: 5010,
        });
        assert_eq!(j["event"], "mithril_not_needed");
        assert_eq!(j["local_immutable_count"], 5000);
        assert_eq!(j["latest_certified_immutable"], 5010);
    }

    #[test]
    fn mithril_significantly_behind() {
        let j = to_json(&Event::MithrilSignificantlyBehind {
            local_immutable_count: 100,
            latest_certified_immutable: 500,
        });
        assert_eq!(j["event"], "mithril_significantly_behind");
        assert_eq!(j["local_immutable_count"], 100);
        assert_eq!(j["latest_certified_immutable"], 500);
    }

    #[test]
    fn mithril_error() {
        let line = serde_json::to_string(&Event::MithrilError {
            code: "PROBE_FAILED".to_string(),
            message: "connection refused".to_string(),
            rebuild: true,
        })
        .unwrap();
        assert_eq!(
            line,
            r#"{"event":"mithril_error","code":"PROBE_FAILED","message":"connection refused","rebuild":true}"#
        );
    }

    #[test]
    fn chain_status_true() {
        let j = to_json(&Event::ChainStatus {
            has_chain: true,
            rebuild_pending: false,
            install_pending: false,
        });
        assert_eq!(j["event"], "chain_status");
        assert_eq!(j["has_chain"], true);
        assert_eq!(j["rebuild_pending"], false);
        assert_eq!(j["install_pending"], false);
    }

    #[test]
    fn chain_status_with_a_rebuild_pending() {
        let line = serde_json::to_string(&Event::ChainStatus {
            has_chain: false,
            rebuild_pending: true,
            install_pending: false,
        })
        .unwrap();
        assert_eq!(
            line,
            r#"{"event":"chain_status","has_chain":false,"rebuild_pending":true,"install_pending":false}"#
        );
    }

    #[test]
    fn chain_status_with_an_install_pending() {
        let line = serde_json::to_string(&Event::ChainStatus {
            has_chain: false,
            rebuild_pending: false,
            install_pending: true,
        })
        .unwrap();
        assert_eq!(
            line,
            r#"{"event":"chain_status","has_chain":false,"rebuild_pending":false,"install_pending":true}"#
        );
    }

    // ── Command deserialization tests ─────────────────────────────────────────

    #[test]
    fn stop_command_deserializes() {
        let cmd: Command = serde_json::from_str(r#"{"cmd":"stop"}"#).unwrap();
        assert!(matches!(cmd, Command::Stop));
    }

    #[test]
    fn start_node_command() {
        let cmd: Command = serde_json::from_str(r#"{"cmd":"start_node"}"#).unwrap();
        assert!(matches!(cmd, Command::StartNode));
    }

    #[test]
    fn start_mithril_defaults() {
        let cmd: Command = serde_json::from_str(r#"{"cmd":"start_mithril"}"#).unwrap();
        match cmd {
            Command::StartMithril { force, wipe_chain } => {
                assert!(!force);
                assert!(!wipe_chain);
            }
            _ => panic!("wrong variant"),
        }
    }

    #[test]
    fn start_mithril_force_and_wipe() {
        let cmd: Command =
            serde_json::from_str(r#"{"cmd":"start_mithril","force":true,"wipe_chain":true}"#)
                .unwrap();
        match cmd {
            Command::StartMithril { force, wipe_chain } => {
                assert!(force);
                assert!(wipe_chain);
            }
            _ => panic!("wrong variant"),
        }
    }

    #[test]
    fn cancel_mithril_command() {
        let cmd: Command = serde_json::from_str(r#"{"cmd":"cancel_mithril"}"#).unwrap();
        assert!(matches!(cmd, Command::CancelMithril));
    }

    #[test]
    fn replay_mithril_ledger_command() {
        let cmd: Command = serde_json::from_str(r#"{"cmd":"replay_mithril_ledger"}"#).unwrap();
        assert!(matches!(cmd, Command::ReplayMithrilLedger));
    }

    #[test]
    fn probe_mithril_command() {
        let cmd: Command = serde_json::from_str(r#"{"cmd":"probe_mithril"}"#).unwrap();
        assert!(matches!(cmd, Command::ProbeMithril));
    }

    #[test]
    fn restart_node_command() {
        let cmd: Command = serde_json::from_str(r#"{"cmd":"restart_node"}"#).unwrap();
        assert!(matches!(cmd, Command::RestartNode));
    }

    #[test]
    fn restart_wallet_command() {
        let cmd: Command = serde_json::from_str(r#"{"cmd":"restart_wallet"}"#).unwrap();
        assert!(matches!(cmd, Command::RestartWallet));
    }

    #[test]
    fn unknown_command_fails() {
        assert!(serde_json::from_str::<Command>(r#"{"cmd":"restart"}"#).is_err());
    }

    #[test]
    fn set_chain_path_with_value() {
        let cmd: Command =
            serde_json::from_str(r#"{"cmd":"set_chain_path","path":"/custom/chain"}"#).unwrap();
        match cmd {
            Command::SetChainPath { path } => assert_eq!(path.as_deref(), Some("/custom/chain")),
            _ => panic!("wrong variant"),
        }
    }

    #[test]
    fn set_chain_path_null_resets_to_default() {
        let cmd: Command = serde_json::from_str(r#"{"cmd":"set_chain_path","path":null}"#).unwrap();
        match cmd {
            Command::SetChainPath { path } => assert!(path.is_none()),
            _ => panic!("wrong variant"),
        }
    }

    #[test]
    fn set_node_extra_args_command() {
        let cmd: Command =
            serde_json::from_str(r#"{"cmd":"set_node_extra_args","args":["+RTS","-c","-RTS"]}"#)
                .unwrap();
        match cmd {
            Command::SetNodeExtraArgs { args } => {
                assert_eq!(args, vec!["+RTS", "-c", "-RTS"]);
            }
            _ => panic!("wrong variant"),
        }
    }

    #[test]
    fn set_node_extra_args_empty() {
        let cmd: Command =
            serde_json::from_str(r#"{"cmd":"set_node_extra_args","args":[]}"#).unwrap();
        match cmd {
            Command::SetNodeExtraArgs { args } => assert!(args.is_empty()),
            _ => panic!("wrong variant"),
        }
    }

    #[test]
    fn set_electron_flags_command() {
        let cmd: Command =
            serde_json::from_str(r#"{"cmd":"set_electron_flags","flags":["--safe-mode"]}"#)
                .unwrap();
        match cmd {
            Command::SetElectronFlags { flags } => {
                assert_eq!(flags, vec!["--safe-mode"]);
            }
            _ => panic!("wrong variant"),
        }
    }

    #[test]
    fn electron_restarting_event() {
        let j = to_json(&Event::ElectronRestarting);
        assert_eq!(j["event"], "electron_restarting");
    }

    #[test]
    fn backend_stop_progress() {
        let j = to_json(&Event::BackendStopProgress {
            stage: "stopping_node".to_string(),
            elapsed_ms: 2000,
            timeout_ms: 300_000,
        });
        assert_eq!(j["event"], "backend_stop_progress");
        assert_eq!(j["stage"], "stopping_node");
        assert_eq!(j["elapsed_ms"], 2000);
        assert_eq!(j["timeout_ms"], 300_000);
    }

    #[test]
    fn node_unrecoverable() {
        let j = to_json(&Event::NodeUnrecoverable { crashes: 5 });
        assert_eq!(j["event"], "node_unrecoverable");
        assert_eq!(j["crashes"], 5);
    }

    #[test]
    fn chain_damage_without_last_good_slot() {
        let line = serde_json::to_string(&Event::ChainDamage {
            kind: ChainDamageKind::LedgerPointMissing,
            slot: Some(200_102_375),
            last_good_slot: None,
            chunk: None,
            file: None,
            node_held: false,
        })
        .unwrap();
        assert_eq!(
            line,
            r#"{"event":"chain_damage","kind":"ledger_point_missing","slot":200102375,"last_good_slot":null,"node_held":false}"#
        );
    }

    #[test]
    fn chain_damage_found_before_the_node_started() {
        let j = to_json(&Event::ChainDamage {
            kind: ChainDamageKind::LedgerPointMissing,
            slot: Some(136_771_192),
            last_good_slot: None,
            chunk: None,
            file: None,
            node_held: true,
        });
        assert_eq!(j["kind"], "ledger_point_missing");
        assert_eq!(j["slot"], 136_771_192u64);
        assert_eq!(j["node_held"], true);
    }

    #[test]
    fn chain_damage_with_last_good_slot() {
        let j = to_json(&Event::ChainDamage {
            kind: ChainDamageKind::WalletChainDiscontinuity,
            slot: Some(200_102_408),
            last_good_slot: Some(200_080_892),
            chunk: None,
            file: None,
            node_held: false,
        });
        assert_eq!(j["kind"], "wallet_chain_discontinuity");
        assert_eq!(j["slot"], 200_102_408u64);
        assert_eq!(j["last_good_slot"], 200_080_892u64);
    }

    #[test]
    fn chain_damage_kinds_serialise_in_snake_case() {
        let kinds = [
            (
                ChainDamageKind::NodeRejectsCanonicalBlock,
                "node_rejects_canonical_block",
            ),
            (ChainDamageKind::LedgerPointMissing, "ledger_point_missing"),
            (
                ChainDamageKind::WalletChainDiscontinuity,
                "wallet_chain_discontinuity",
            ),
            (
                ChainDamageKind::ImmutableFileMissing,
                "immutable_file_missing",
            ),
        ];
        for (kind, expected) in kinds {
            let j = to_json(&Event::ChainDamage {
                kind,
                slot: None,
                last_good_slot: None,
                chunk: None,
                file: None,
                node_held: false,
            });
            assert_eq!(j["kind"], expected);
        }
    }

    #[test]
    fn chain_damage_names_the_immutable_file() {
        let j = to_json(&Event::ChainDamage {
            kind: ChainDamageKind::ImmutableFileMissing,
            slot: None,
            last_good_slot: None,
            chunk: Some(4929),
            file: Some("04929.primary".to_string()),
            node_held: true,
        });
        assert_eq!(j["kind"], "immutable_file_missing");
        assert_eq!(j["chunk"], 4929);
        assert_eq!(j["file"], "04929.primary");
        assert_eq!(j["node_held"], true);
    }

    #[test]
    fn mithril_waiting_for_network() {
        let line =
            serde_json::to_string(&Event::MithrilWaitingForNetwork { waiting: true }).unwrap();
        assert_eq!(
            line,
            r#"{"event":"mithril_waiting_for_network","waiting":true}"#
        );
    }

    #[test]
    fn node_silence_events() {
        let line = serde_json::to_string(&Event::NodeSilent { silent_secs: 300 }).unwrap();
        assert_eq!(line, r#"{"event":"node_silent","silent_secs":300}"#);
        let line = serde_json::to_string(&Event::NodeOutputResumed).unwrap();
        assert_eq!(line, r#"{"event":"node_output_resumed"}"#);
    }

    #[test]
    fn install_update_command() {
        let cmd: Command =
            serde_json::from_str(r#"{"cmd":"install_update","path":"C:\\x\\installer.exe"}"#)
                .unwrap();
        match cmd {
            Command::InstallUpdate { path, args } => {
                assert_eq!(path, "C:\\x\\installer.exe");
                assert!(args.is_empty());
            }
            _ => panic!("wrong variant"),
        }
    }

    #[test]
    fn update_installer_events() {
        let j = to_json(&Event::UpdateInstallerLaunched { pid: 4321 });
        assert_eq!(j["event"], "update_installer_launched");
        assert_eq!(j["pid"], 4321);
        let j = to_json(&Event::UpdateInstallerFailed {
            message: "not found".to_string(),
        });
        assert_eq!(j["event"], "update_installer_failed");
        assert_eq!(j["message"], "not found");
    }

    #[test]
    fn electron_started() {
        let j = to_json(&Event::ElectronStarted { pid: 7777 });
        assert_eq!(j["event"], "electron_started");
        assert_eq!(j["pid"], 7777);
    }

    #[test]
    fn electron_exited_with_code() {
        let j = to_json(&Event::ElectronExited {
            code: Some(0),
            signal: None,
        });
        assert_eq!(j["event"], "electron_exited");
        assert_eq!(j["code"], 0);
        assert!(j["signal"].is_null());
    }

    #[test]
    fn electron_exited_with_signal() {
        let j = to_json(&Event::ElectronExited {
            code: None,
            signal: Some("SIGKILL".into()),
        });
        assert_eq!(j["event"], "electron_exited");
        assert!(j["code"].is_null());
        assert_eq!(j["signal"], "SIGKILL");
    }

    #[test]
    fn activate_window_event() {
        let j = to_json(&Event::ActivateWindow);
        assert_eq!(j["event"], "activate_window");
    }

    #[test]
    fn migrate_state_saved_event() {
        let j = to_json(&Event::MigrateStateSaved);
        assert_eq!(j["event"], "migrate_state_saved");
    }

    #[test]
    fn repair_wallet_databases_command() {
        let cmd: Command = serde_json::from_str(r#"{"cmd":"repair_wallet_databases"}"#).unwrap();
        assert!(matches!(cmd, Command::RepairWalletDatabases));
    }

    #[test]
    fn wallet_db_damaged_event() {
        let line = serde_json::to_string(&Event::WalletDbDamaged {
            files: vec!["she.0123456789abcdef0123456789abcdef01234567.sqlite".to_string()],
        })
        .unwrap();
        assert_eq!(
            line,
            r#"{"event":"wallet_db_damaged","files":["she.0123456789abcdef0123456789abcdef01234567.sqlite"]}"#
        );
    }

    #[test]
    fn wallet_db_repair_event() {
        let j = to_json(&Event::WalletDbRepair {
            backup_dir: Some("/state/wallet-db-backups/20261115T093000Z".to_string()),
            results: vec![
                WalletDbRepairResult {
                    file: "she.a.sqlite".to_string(),
                    outcome: WalletDbRepairOutcome::Repaired,
                    detail: "added seq_state.change_addr_mode".to_string(),
                },
                WalletDbRepairResult {
                    file: "she.b.sqlite".to_string(),
                    outcome: WalletDbRepairOutcome::Refused,
                    detail: "wallet.name is missing".to_string(),
                },
                WalletDbRepairResult {
                    file: "she.c.sqlite".to_string(),
                    outcome: WalletDbRepairOutcome::BackupFailed,
                    detail: "disk full".to_string(),
                },
                WalletDbRepairResult {
                    file: "she.d.sqlite".to_string(),
                    outcome: WalletDbRepairOutcome::RepairFailed,
                    detail: "database is locked".to_string(),
                },
            ],
        });
        assert_eq!(j["event"], "wallet_db_repair");
        assert_eq!(j["backup_dir"], "/state/wallet-db-backups/20261115T093000Z");
        assert_eq!(j["results"][0]["file"], "she.a.sqlite");
        assert_eq!(j["results"][0]["outcome"], "repaired");
        assert_eq!(j["results"][1]["outcome"], "refused");
        assert_eq!(j["results"][2]["outcome"], "backup_failed");
        assert_eq!(j["results"][2]["detail"], "disk full");
        assert_eq!(j["results"][3]["outcome"], "repair_failed");
    }

    #[test]
    fn wallet_db_repair_outcomes_log_as_they_are_sent() {
        for outcome in [
            WalletDbRepairOutcome::Repaired,
            WalletDbRepairOutcome::Refused,
            WalletDbRepairOutcome::BackupFailed,
            WalletDbRepairOutcome::RepairFailed,
        ] {
            assert_eq!(serde_json::to_value(outcome).unwrap(), outcome.as_str());
        }
    }

    #[test]
    fn wallet_db_repair_event_without_a_backup() {
        let line = serde_json::to_string(&Event::WalletDbRepair {
            backup_dir: None,
            results: vec![],
        })
        .unwrap();
        assert_eq!(
            line,
            r#"{"event":"wallet_db_repair","backup_dir":null,"results":[]}"#
        );
    }
}
