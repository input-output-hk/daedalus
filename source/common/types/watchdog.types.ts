// WatchdogState — snapshot of watchdog state, returned by poll channel
export interface WatchdogState {
  watchdogPid: number;
  nodePid: number;
  walletPid: number;
  nodeStartedAt: number | null;
  walletStartedAt: number | null;
  walletRestartCount: number;
  walletPort: number | null;
  hasChain: boolean | null;
  nodeStartupPhase: string | null;
  blockSyncProgress: {
    replayedBlock: number;
    validatingChunk: number;
    pushingLedger: number;
  };
  // Whether the watchdog's configuration has a Mithril block, as its
  // watchdog_started event says; null until that event, or when the event
  // does not say. Without one the watchdog runs no Mithril sync, so none is
  // offered.
  mithrilAvailable: boolean | null;
  mithrilPhase: string | null;
  mithrilProgress: MithrilProgress | null;
  // True while a Mithril download has stalled and the watchdog cannot reach
  // the aggregator; mithril-client continues by itself when the network
  // returns
  mithrilWaitingForNetwork: boolean;
  lastError: string | null;
  // The code of the mithril_error that set lastError; null when lastError
  // came from an error without one
  lastErrorCode: string | null;
  // Counts the mithril_error events, so the renderer can tell a new error
  // from the one it already shows
  mithrilErrorCount: number;
  // The last hole in the chain database the watchdog detected; cleared when a
  // node starts or a Mithril sync begins
  chainDamage: ChainDamage | null;
  // The last detection of the session, which Diagnostics shows; unlike
  // chainDamage it survives a node start, and clears only when the chain it
  // was found in is gone or a rebuild has replaced it
  lastChainDamage: ChainDamage | null;
  // True when the watchdog found chainDamage before starting the node, or
  // stopped the node because of it, and does not start it; cleared when a node
  // starts or a Mithril sync begins
  nodeHeld: boolean;
  // True when lastError came from a rebuild, so Retry repeats the rebuild
  lastErrorRebuild: boolean;
  // True when a rebuild was confirmed and has not finished, e.g. the app was
  // closed after the chain data was deleted
  rebuildPending: boolean;
  // True when a Mithril install began changing the chain data and did not
  // finish, e.g. the app was closed during a first download's install; unlike
  // rebuildPending no old chain data was removed
  installPending: boolean;
  // True after a Mithril install failed part-way: the watchdog starts no node
  // and ignores start_node until a Mithril sync installs a database
  installRetryRequired: boolean;
  walletUnrecoverable: boolean;
  nodeSocketWaitMs: number | null;
  walletReadyWaitMs: number | null;
  nodeForceKilled: boolean;
  lastWalletExitCode: number | null;
  lastWalletExitSignal: string | null;
  // Times the watchdog restarted cardano-wallet because its API stopped
  // answering while the process was still running
  walletUnresponsiveRestarts: number;
  // The latest such event; willRestart is false once the watchdog has stopped
  // restarting the wallet by itself
  lastWalletUnresponsive: WalletUnresponsive | null;
  // Times the watchdog restarted cardano-node because it had no established
  // peers while the network was reachable
  nodeNoPeersRestarts: number;
  // The latest such event; willRestart is false once the watchdog has stopped
  // restarting the node by itself
  lastNodeNoPeers: NodeNoPeers | null;
  // Set once when probe fires and node is significantly behind certified tip
  mithrilSignificantlyBehind: {
    localImmutableCount: number;
    latestCertifiedImmutable: number;
  } | null;
  // Chain storage paths (Daedalus config, not watchdog state)
  defaultChainPath: string | null;
  customChainPath: string | null;
  // Runtime overrides (from watchdog-state.json)
  nodeExtraArgs: string[];
  // True once Daedalus has asked the watchdog to stop the backend and quit
  shutdownRequested: boolean;
  // Latest progress of a backend stop; null while nothing is being stopped
  backendStopProgress: BackendStopProgress | null;
  // cardano-node crashed too often; the watchdog waits for a retry
  nodeUnrecoverable: boolean;
  // Seconds cardano-node has written no output while starting, once the
  // watchdog reports the silence; null while the node writes
  nodeSilentSecs: number | null;
  // Counts the silences reported, so a prompt dismissed for one shows again
  // for the next
  nodeSilenceEpisode: number;
  // The silence whose prompt the user dismissed; kept here, not in the
  // renderer, so a reload of the window does not show that prompt again
  dismissedSilenceEpisode: number;
  // A restart the user asked for, until it has stopped the process
  requestedRestart: RequestedRestart | null;
  // Not now on the damaged data screen, which lasts until Daedalus restarts;
  // kept here, not in the renderer, so a reload of the window does not show
  // the screen again
  chainDamageDismissed: boolean;
  // Wallet databases an older Daedalus changed so that they cannot be opened,
  // and the state of their repair; null until the check finds one
  walletDbDamage: WalletDbDamage | null;
}

// WalletDbRepairOutcome — what the repair did to one wallet database file:
// repaired it; refused it, as it is not in the state the repair is for; or
// left it unchanged because its backup or the repair failed.
export type WalletDbRepairOutcome =
  | 'repaired'
  | 'refused'
  | 'backup_failed'
  | 'repair_failed';

// WalletDbRepairResult — the repair's result for one wallet database file,
// from a wallet_db_repair event. detail names the columns added, or says why
// the file was refused or what failed. watchdog.log records the same; the
// screen does not show it.
export type WalletDbRepairResult = {
  file: string;
  outcome: WalletDbRepairOutcome;
  detail: string;
};

// WalletDbDamage — wallet database files that an older Daedalus changed so
// that Cardano wallet cannot open them, from wallet_db_damaged events, and
// their repair: 'requested' once the repair is sent, 'done' with its results
// and backup folder once the watchdog reports it. files then lists only the
// files the repair did not repair. dismissed is set by Not now, or by
// Continue after the results, and lasts until Daedalus restarts.
export type WalletDbDamage = {
  files: Array<string>;
  repair: 'none' | 'requested' | 'done';
  results: Array<WalletDbRepairResult>;
  backupDir: string | null;
  dismissed: boolean;
};

// WalletDbRepairView — what the wallet repair screen shows: the offer to
// repair the wallet databases an older Daedalus changed, the repair while it
// runs, or its results.
export type WalletDbRepairView = 'offer' | 'repairing' | 'done';

// WalletUnresponsive — the latest wallet_unresponsive event, with the time
// Daedalus received it.
export type WalletUnresponsive = {
  at: number;
  lastError: string;
  willRestart: boolean;
};

// NodeNoPeers — the latest node_no_peers event, with the time Daedalus
// received it. trigger is `metrics` or `log`.
export type NodeNoPeers = {
  at: number;
  trigger: string;
  willRestart: boolean;
};

// BackendStopProgress — from backend_stop_progress events, emitted while the
// watchdog stops cardano-wallet or cardano-node. elapsedMs counts from the
// start of the stage; timeoutMs is when the watchdog kills the process.
export type BackendStopStage = 'stopping_wallet' | 'stopping_node';

export type BackendStopProgress = {
  stage: BackendStopStage;
  elapsedMs: number;
  timeoutMs: number;
};

// RequestedRestart — a restart the user asked for (Help > RTS flags,
// Diagnostics, a chain storage change). 'node' lasts until the new node
// starts; 'wallet' until the restarted wallet is ready.
export type RequestedRestart = 'node' | 'wallet';

// ChainDamageKind — which log signature identified a hole in the chain
// database, from the `kind` of chain_damage events.
export type ChainDamageKind =
  | 'node_rejects_canonical_block'
  | 'ledger_point_missing'
  | 'wallet_chain_discontinuity'
  | 'immutable_file_missing';

// ChainDamageEvent — a chain_damage event as the watchdog writes it.
// last_good_slot is set only for wallet_chain_discontinuity. chunk and file name
// the ImmutableDB file and are set only for immutable_file_missing. node_held
// is true when the damage was found before the node started, or the node was
// stopped because of it, and the watchdog then does not start it.
export type ChainDamageEvent = {
  event: 'chain_damage';
  kind: ChainDamageKind;
  slot: number | null;
  last_good_slot: number | null;
  chunk?: number | null;
  file?: string | null;
  node_held: boolean;
};

// ChainDamage — the polled form of a chain_damage event. detectedAt is the
// ISO time the main process received the event.
export type ChainDamage = {
  kind: ChainDamageKind;
  slot: number | null;
  lastGoodSlot: number | null;
  // Set only for immutable_file_missing: the chunk number and the file name
  // in the chain's immutable folder, such as 04929.primary
  chunk?: number | null;
  file?: string | null;
  detectedAt: string;
};

// MithrilProgress — from mithril_progress events
export interface MithrilProgress {
  filesDownloaded: number;
  filesTotal: number;
  bytesDownloaded: number;
  bytesTotal: number;
  secondsElapsed: number;
  stepNum: number;
  totalSteps: number;
  phase: 'snapshot' | 'ledger';
}

// LoadingPhase — what the renderer loading screen uses
export type LoadingPhase =
  | 'starting'
  | 'chain-storage-setup'
  | 'bootstrap-decision'
  | 'mithril-syncing'
  | 'chain-damaged'
  | 'wallet-db-damaged'
  | 'node-starting'
  | 'ready'
  | 'error'
  | 'stopping';

// MithrilCommand — renderer→main commands forwarded to watchdog
export type MithrilCommand =
  | { cmd: 'start_mithril' }
  | { cmd: 'start_mithril'; force: true }
  | { cmd: 'start_mithril'; wipe_chain: true }
  | { cmd: 'start_node' }
  | { cmd: 'cancel_mithril' }
  | { cmd: 'replay_mithril_ledger' }
  | { cmd: 'probe_mithril' }
  | { cmd: 'restart_node' }
  | { cmd: 'restart_wallet' }
  | { cmd: 'set_chain_path'; path: string | null }
  | { cmd: 'set_node_extra_args'; args: string[] }
  | { cmd: 'set_electron_flags'; flags: string[] }
  // Kept by main, which records the dismissed silence and does not forward it
  | { cmd: 'dismiss_node_silence'; episode: number }
  // Kept by main, which records Not now on the damaged data screen and does
  // not forward it
  | { cmd: 'dismiss_chain_damage' }
  | { cmd: 'repair_wallet_databases' }
  // Kept by main, which records Not now or Continue on the wallet repair
  // screen and does not forward it
  | { cmd: 'dismiss_wallet_db_damage' }
  | {
      cmd: 'migrate_state';
      chain_path: string | null;
      electron_flags: string[];
      node_extra_args: string[];
    };

// MithrilPhase — string discriminant from mithril_status events
export type MithrilPhase =
  | 'preparing'
  | 'downloading'
  | 'verifying'
  | 'converting'
  | 'installing'
  | 'finalizing'
  | 'completed'
  | 'cancelled'
  | 'error';

// Compatibility aliases — existing loading-screen components import these.
// They map the old state-machine constants to LoadingPhase strings so the
// components work without structural changes.
export type CardanoNodeState = string;

export const CardanoNodeStates = {
  STARTING: 'node-starting',
  RUNNING: 'node-starting',
  EXITING: 'stopping',
  STOPPING: 'stopping',
  STOPPED: 'error',
  UPDATING: 'node-starting',
  UPDATED: 'node-starting',
  CRASHED: 'error',
  ERRORED: 'error',
  UNRECOVERABLE: 'error',
  READY: 'ready',
} as const;

// ChainStorageValidation — result of validating a user-chosen chain storage path
export type ChainStorageValidationReason =
  | 'path-not-found'
  | 'not-writable'
  | 'inside-state-dir'
  | 'is-managed-child'
  | 'insufficient-space'
  | 'path-is-file'
  | 'chain-entry-not-directory'
  | 'chain-subdirectory-not-database'
  | 'chain-subdirectory-other-network'
  | 'unknown';

export interface ChainStorageValidation {
  isValid: boolean;
  path?: string | null;
  resolvedPath?: string;
  reason?: ChainStorageValidationReason;
  availableSpaceBytes?: number;
  requiredSpaceBytes?: number;
  chainSubdirectoryStatus?: 'existing-directory' | 'will-create';
}

// Compat aliases for Mithril component imports that referenced deleted type files.
export type MithrilBootstrapStatus = string;
export type MithrilPartialSyncStatus = string;
export type MithrilSyncStatus = string;
// eslint-disable-next-line @typescript-eslint/no-explicit-any
export type MithrilProgressItem = any;
// eslint-disable-next-line @typescript-eslint/no-explicit-any
export type MithrilBootstrapError = any;
export type MithrilBootstrapErrorStage = string;
export interface MithrilSnapshotItem {
  digest: string;
  createdAt: string;
  size: number;
  [key: string]: unknown;
}
// eslint-disable-next-line @typescript-eslint/no-explicit-any
export type MithrilBootstrapStatusUpdate = any;
export const isMithrilPartialSyncRestoreCompleteStatus = (
  _s: string
): boolean => false;
export const isMithrilBootstrapRestoreCompleteStatus = (_s: string): boolean =>
  false;
export const isMithrilSyncRestoreCompleteStatus = (_s: string): boolean =>
  false;

// Partial sync error types (used by partialSyncErrorCopy.ts)
export type MithrilPartialSyncErrorCode =
  | 'PARTIAL_SYNC_LATEST_DRIFT'
  | 'PARTIAL_SYNC_STAGED_DB_INVALID'
  | 'PARTIAL_SYNC_DOWNLOAD_COMMAND_FAILED'
  | 'PARTIAL_SYNC_CONVERSION_FAILED'
  | 'PARTIAL_SYNC_INSUFFICIENT_DISK_SPACE'
  | 'PARTIAL_SYNC_METADATA_UNAVAILABLE'
  | 'PARTIAL_SYNC_DISABLED'
  | 'PARTIAL_SYNC_ALREADY_RUNNING'
  | 'PARTIAL_SYNC_START_NOT_ALLOWED'
  | 'PARTIAL_SYNC_LAYOUT_UNSUPPORTED'
  | 'PARTIAL_SYNC_CANCEL_NOT_ALLOWED'
  | 'PARTIAL_SYNC_RECOVERY_NOT_ALLOWED'
  | 'PARTIAL_SYNC_MANAGED_CHAIN_INVALID'
  | 'PARTIAL_SYNC_IMMUTABLE_INVALID'
  | 'PARTIAL_SYNC_PROTOCOL_MAGIC_INVALID'
  | 'PARTIAL_SYNC_IMMUTABLE_POSITION_UNAVAILABLE'
  | 'PARTIAL_SYNC_STAGING_INSIDE_MANAGED_CHAIN';

export type MithrilPartialSyncErrorStage =
  | 'downloading'
  | 'verifying'
  | 'converting'
  | 'installing'
  | 'preparing'
  | 'finalizing'
  | 'starting-node'
  | 'stopping-node';

export interface MithrilPartialSyncError {
  code?: MithrilPartialSyncErrorCode;
  stage?: MithrilPartialSyncErrorStage;
  message?: string;
  logPath?: string;
}
