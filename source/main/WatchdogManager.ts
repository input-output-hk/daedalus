import { createInterface } from 'readline';
import type { Interface as ReadlineInterface } from 'readline';
import net from 'net';
import { logger } from './utils/logging';
import type {
  BackendStopProgress,
  ChainDamage,
  ChainDamageKind,
  RequestedRestart,
  WalletDbDamage,
  WalletDbRepairResult,
  WalletUnresponsive,
  NodeNoPeers,
} from '../common/types/watchdog.types';

// ---------------------------------------------------------------------------
// Types
// ---------------------------------------------------------------------------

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

export interface WatchdogState {
  // Identity
  watchdogPid: number;
  nodePid: number;
  walletPid: number;
  nodeStartedAt: number | null;
  walletStartedAt: number | null;
  walletRestartCount: number;
  walletPort: number | null;

  // Chain/sync
  hasChain: boolean | null;
  nodeStartupPhase: string | null;
  blockSyncProgress: {
    replayedBlock: number;
    validatingChunk: number;
    pushingLedger: number;
  };

  // Mithril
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

  // Mithril probe result: set when node is significantly behind the certified tip
  mithrilSignificantlyBehind: {
    localImmutableCount: number;
    latestCertifiedImmutable: number;
  } | null;

  // Error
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

  // Diagnostics
  nodeSocketWaitMs: number | null;
  walletReadyWaitMs: number | null;
  nodeForceKilled: boolean;
  lastWalletExitCode: number | null;
  lastWalletExitSignal: string | null;
  // Restarts of cardano-wallet for not answering, and the latest such event
  walletUnresponsiveRestarts: number;
  lastWalletUnresponsive: WalletUnresponsive | null;
  // Restarts of cardano-node for having no established peers, and the latest
  // such event
  nodeNoPeersRestarts: number;
  lastNodeNoPeers: NodeNoPeers | null;
  // Runtime overrides (from watchdog-state.json)
  nodeExtraArgs: string[];

  // Shutdown
  shutdownRequested: boolean;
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
  // and the state of their repair; null until the check finds one. Kept here,
  // not in the renderer, so a reload of the window keeps Not now and the
  // results.
  walletDbDamage: WalletDbDamage | null;
}

// No wallet database damage reported yet, and no repair asked for
const NO_WALLET_DB_DAMAGE: WalletDbDamage = {
  files: [],
  repair: 'none',
  results: [],
  backupDir: null,
  dismissed: false,
};

type EventHandler = (event: Record<string, unknown>) => void;

// ---------------------------------------------------------------------------
// WatchdogManager
// ---------------------------------------------------------------------------

// How long stop() waits for the watchdog's first answer to the stop command.
export const STOP_ACK_TIMEOUT_MS = 30_000;

// How long stop() keeps waiting past the bound the watchdog reports for the
// stage it is in. The watchdog kills a process that reaches that bound, so
// this only expires when the watchdog itself has stopped responding.
export const STOP_MARGIN_MS = 30_000;

// How long stop() waits, after the watchdog has reported the backend stopped,
// for its report on starting a requested update installer.
export const INSTALLER_RESULT_TIMEOUT_MS = 30_000;

// What came of an install_update request. message says why it failed.
export type InstallerResult = { launched: boolean; message: string | null };

// The code of the mithril_error a Mithril install that failed part-way reports
const INSTALL_FAILED_CODE = 'INSTALL_FAILED';

class WatchdogManager {
  private rl: ReadlineInterface | null = null;
  private socket: net.Socket | null = null;
  private handlers: EventHandler[] = [];
  private state: WatchdogState = WatchdogManager.makeInitialState();

  // wallet-ready promise plumbing
  private _walletReadyResolve: ((port: number) => void) | null = null;
  private _walletReadyReject: ((reason: string) => void) | null = null;
  walletReadyPromise: Promise<number> = new Promise(() => {});
  private _pendingRejection: string | null = null;

  // stop() plumbing
  private _channelClosed = false;
  private _watchdogStopped = false;
  private _stopPromise: Promise<void> | null = null;
  private _finishStop: (() => void) | null = null;
  private _stopTimer: ReturnType<typeof setTimeout> | null = null;
  private _stopDeadline = 0;

  // True from node_started until the node exits or is stopped
  private _nodeRunning = false;

  // install_update plumbing: requested, then the watchdog's answer
  private _installRequested = false;
  private _installResult: InstallerResult | null = null;

  private static makeInitialState(): WatchdogState {
    return {
      watchdogPid: 0,
      nodePid: 0,
      walletPid: 0,
      nodeStartedAt: null,
      walletStartedAt: null,
      walletRestartCount: 0,
      walletPort: null,
      hasChain: null,
      nodeStartupPhase: null,
      mithrilAvailable: null,
      blockSyncProgress: {
        replayedBlock: 0,
        validatingChunk: 0,
        pushingLedger: 0,
      },
      mithrilPhase: null,
      mithrilProgress: null,
      mithrilWaitingForNetwork: false,
      mithrilSignificantlyBehind: null,
      lastError: null,
      lastErrorCode: null,
      mithrilErrorCount: 0,
      chainDamage: null,
      lastChainDamage: null,
      nodeHeld: false,
      lastErrorRebuild: false,
      rebuildPending: false,
      installPending: false,
      installRetryRequired: false,
      walletUnrecoverable: false,
      nodeSocketWaitMs: null,
      walletReadyWaitMs: null,
      nodeForceKilled: false,
      lastWalletExitCode: null,
      lastWalletExitSignal: null,
      walletUnresponsiveRestarts: 0,
      lastWalletUnresponsive: null,
      nodeNoPeersRestarts: 0,
      lastNodeNoPeers: null,
      nodeExtraArgs: [],
      shutdownRequested: false,
      backendStopProgress: null,
      nodeUnrecoverable: false,
      nodeSilentSecs: null,
      nodeSilenceEpisode: 0,
      dismissedSilenceEpisode: 0,
      requestedRestart: null,
      chainDamageDismissed: false,
      walletDbDamage: null,
    };
  }

  // ---------------------------------------------------------------------------
  // Lifecycle
  // ---------------------------------------------------------------------------

  // In the new architecture watchdog is PID 1 and spawned Electron as a child.
  // On Windows, events and commands travel over a named pipe (DAEDALUS_IPC_PIPE)
  // because Chromium may reassign stdin/stdout handles during browser-process
  // startup. On other platforms stdin/stdout are used as before.
  start(): void {
    this.state = WatchdogManager.makeInitialState();
    this._pendingRejection = null;

    this.walletReadyPromise = new Promise<number>((resolve, reject) => {
      this._walletReadyResolve = resolve;
      this._walletReadyReject = reject;
    });

    const pipeName = process.env.DAEDALUS_IPC_PIPE;

    let rl: ReadlineInterface;

    if (pipeName) {
      logger.info('WatchdogManager: connecting to IPC named pipe', {
        pipeName,
      });
      const socket = net.createConnection({ path: pipeName });
      this.socket = socket;

      socket.on('error', (err) => {
        logger.error('WatchdogManager: IPC pipe error', { error: String(err) });
      });

      rl = createInterface({ input: socket, crlfDelay: Infinity });
    } else {
      logger.info('WatchdogManager: listening on stdin (watchdog is parent)');
      rl = createInterface({ input: process.stdin, crlfDelay: Infinity });
    }

    this._attachChannel(rl);
  }

  // Reads watchdog events from `rl`, one JSON object per line.
  private _attachChannel(rl: ReadlineInterface): void {
    this.rl = rl;

    rl.on('line', (line) => {
      if (!line.trim()) return;
      let event: Record<string, unknown>;
      try {
        event = JSON.parse(line);
      } catch (e) {
        logger.warn('WatchdogManager: failed to parse IPC line', { line });
        return;
      }
      this.handleEvent(event);
    });

    // Pipe/socket closes when watchdog exits or disconnects.
    rl.on('close', () => {
      logger.info('WatchdogManager: IPC channel closed (watchdog exited)');
      this.socket = null;
      this._channelClosed = true;
      this._finishStop?.();
      if (this._pendingRejection != null) {
        this._walletReadyReject?.(this._pendingRejection);
      } else {
        this._walletReadyReject?.('watchdog_exited_unexpectedly');
      }
      this._walletReadyResolve = null;
      this._walletReadyReject = null;
    });
  }

  // ---------------------------------------------------------------------------
  // Commands
  // ---------------------------------------------------------------------------

  sendCommand(cmd: object): void {
    if (this._keepCommand(cmd)) return;
    const line = JSON.stringify(cmd) + '\n';
    if (this.socket) {
      if (!this.socket.writable) {
        logger.warn(
          'WatchdogManager: sendCommand called but IPC pipe not writable',
          { cmd }
        );
        return;
      }
      this.socket.write(line);
      this._noteRequestedRestart(cmd);
      this._noteMithrilCommand(cmd);
      this._noteWalletDbRepair(cmd);
      return;
    }
    if (!process.stdout.writable) {
      logger.warn(
        'WatchdogManager: sendCommand called but stdout not writable',
        { cmd }
      );
      return;
    }
    process.stdout.write(line);
    this._noteRequestedRestart(cmd);
    this._noteMithrilCommand(cmd);
    this._noteWalletDbRepair(cmd);
  }

  // Commands that main answers itself and does not send to the watchdog.
  // The silence prompt the user dismissed is recorded here, beside the
  // silence count, and so is Not now on the damaged data screen, so the
  // renderer reads both back after a reload of the window.
  private _keepCommand(cmd: object): boolean {
    const { cmd: name, episode } = cmd as { cmd?: string; episode?: unknown };
    if (name === 'dismiss_chain_damage') {
      this.state.chainDamageDismissed = true;
      return true;
    }
    if (name === 'dismiss_wallet_db_damage') {
      if (this.state.walletDbDamage) {
        this.state.walletDbDamage = {
          ...this.state.walletDbDamage,
          dismissed: true,
        };
      }
      return true;
    }
    if (name !== 'dismiss_node_silence') return false;
    if (typeof episode === 'number') {
      this.state.dismissedSilenceEpisode = Math.max(
        this.state.dismissedSilenceEpisode,
        episode
      );
    }
    return true;
  }

  // A new Mithril run or a node start ends the error of the previous run, so
  // a stale rebuild flag cannot change what Retry does next.
  private _noteMithrilCommand(cmd: object): void {
    const { cmd: name } = cmd as { cmd?: string };
    if (name === 'start_mithril') {
      this.state.lastErrorRebuild = false;
    } else if (name === 'start_node') {
      // The watchdog ignores start_node while it waits for an install after a
      // failed one, so the error stays where it is.
      if (this.state.installRetryRequired) return;
      this.state.lastErrorRebuild = false;
      // The user moved on from a Mithril error; without this the error view
      // stays up while the node syncs.
      this.state.mithrilPhase = null;
      this.state.mithrilProgress = null;
    }
  }

  // The repair runs before the wallet next starts; the watchdog reports it
  // with wallet_db_repair.
  private _noteWalletDbRepair(cmd: object): void {
    if ((cmd as { cmd?: string }).cmd !== 'repair_wallet_databases') return;
    this.state.walletDbDamage = {
      ...(this.state.walletDbDamage ?? NO_WALLET_DB_DAMAGE),
      repair: 'requested',
    };
  }

  // Commands that make the watchdog stop and start a running process again.
  // Sent while the node is not running they restart nothing.
  private _noteRequestedRestart(cmd: object): void {
    if (!this._nodeRunning) return;
    const name = (cmd as { cmd?: string }).cmd;
    if (
      name === 'restart_node' ||
      name === 'set_node_extra_args' ||
      name === 'set_chain_path'
    ) {
      this.state.requestedRestart = 'node';
    } else if (
      name === 'restart_wallet' &&
      this.state.requestedRestart !== 'node'
    ) {
      this.state.requestedRestart = 'wallet';
    }
  }

  // Asks the watchdog to stop the backend and resolves once it reports that it
  // has stopped, or its IPC channel closes. Every call returns the same promise,
  // so a second quit request neither sends a second stop nor resolves early.
  //
  // The watchdog bounds every stage of a stop and reports each stage with its
  // bound in backend_stop_progress events. The safety timer below is extended
  // past each reported bound, so it only fires when the watchdog has stopped
  // answering.
  stop(): Promise<void> {
    if (this._stopPromise) return this._stopPromise;
    this.state.shutdownRequested = true;
    this._stopPromise = new Promise<void>((resolve) => {
      if (!this.rl || this._channelClosed || this._watchdogStopped) {
        resolve();
        return;
      }
      this._finishStop = () => {
        if (this._stopTimer) clearTimeout(this._stopTimer);
        this._stopTimer = null;
        this._finishStop = null;
        resolve();
      };
      this._extendStopDeadline(STOP_ACK_TIMEOUT_MS);
      this.sendCommand({ cmd: 'stop' });
    });
    return this._stopPromise;
  }

  // Asks the watchdog to start the update installer at `path` once it has
  // stopped cardano-wallet and cardano-node, which the installer replaces. The
  // watchdog treats it as a stop; stop() then also waits for its answer.
  requestInstall(path: string, args: Array<string> = []): void {
    this._installRequested = true;
    this.sendCommand({ cmd: 'install_update', path, args });
  }

  // null when no installer was requested. Otherwise the watchdog's answer, or
  // a failure when none came before stop() resolved.
  getInstallResult(): InstallerResult | null {
    if (!this._installRequested) return null;
    return (
      this._installResult ?? {
        launched: false,
        message: 'The watchdog did not report starting the installer.',
      }
    );
  }

  private _extendStopDeadline(ms: number): void {
    const deadline = Date.now() + ms;
    if (this._stopTimer && deadline <= this._stopDeadline) return;
    if (this._stopTimer) clearTimeout(this._stopTimer);
    this._stopDeadline = deadline;
    this._stopTimer = setTimeout(() => {
      logger.warn(
        'WatchdogManager: watchdog gave no stop progress in time; proceeding',
        { waitedMs: ms, backendStopProgress: this.state.backendStopProgress }
      );
      this._finishStop?.();
    }, ms);
  }

  // ---------------------------------------------------------------------------
  // Event handlers
  // ---------------------------------------------------------------------------

  onEvent(handler: EventHandler): void {
    this.handlers.push(handler);
  }

  getState(): WatchdogState {
    return this.state;
  }

  // ---------------------------------------------------------------------------
  // Private: event dispatch & state updates
  // ---------------------------------------------------------------------------

  private handleEvent(event: Record<string, unknown>): void {
    const eventType = event.event as string | undefined;
    const isRepeatedStopProgress =
      eventType === 'backend_stop_progress' &&
      this.state.backendStopProgress?.stage === event.stage;
    if (
      eventType !== 'node_block_sync_progress' &&
      eventType !== 'mithril_progress' &&
      !isRepeatedStopProgress
    ) {
      logger.info('WatchdogManager event:', { ...event });
    }

    const s = this.state;

    switch (eventType) {
      case 'watchdog_started':
        s.watchdogPid = event.pid as number;
        s.nodeExtraArgs = (event.node_extra_args as string[]) ?? [];
        // A watchdog older than the mithril field leaves it unknown, and an
        // unknown answer keeps Mithril on offer.
        s.mithrilAvailable =
          typeof event.mithril === 'boolean' ? event.mithril : null;
        break;

      case 'chain_status':
        s.hasChain = event.has_chain as boolean;
        s.rebuildPending = event.rebuild_pending === true;
        s.installPending = event.install_pending === true;
        // The watchdog reports no chain once a rebuild deleted it, which also
        // ends the wait after a failed install.
        s.installRetryRequired = false;
        // The watchdog reports the chain only while no node runs, before it
        // starts one or while it waits for the user's choice, so a requested
        // restart has nothing left to stop.
        s.requestedRestart = null;
        // No chain is left that a node starts on without the user's choice:
        // a rebuild deleted it, or the location holds none. The damage found
        // before is no longer that of the chain in use; each node run, and
        // the check before each node start, look for damage in the chain the
        // node then uses.
        if (event.has_chain === false) s.lastChainDamage = null;
        break;

      case 'node_started':
        s.nodePid = event.pid as number;
        s.nodeStartedAt = event.started_at_unix_ms as number;
        // Reset wallet and startup state so the renderer goes back to
        // 'node-starting' while the restarted node works through its
        // startup sequence before the wallet comes up again.
        s.walletPort = null;
        s.walletPid = 0;
        s.walletStartedAt = null;
        s.nodeStartupPhase = null;
        s.backendStopProgress = null;
        // A node start is a retry or restart: whatever was unrecoverable
        // before is being tried again, and a requested restart has stopped
        // the old node.
        s.nodeUnrecoverable = false;
        s.walletUnrecoverable = false;
        s.requestedRestart = null;
        s.nodeSilentSecs = null;
        s.mithrilWaitingForNetwork = false;
        // The new node reports its own damage from its own output.
        s.chainDamage = null;
        s.nodeHeld = false;
        // A running node means no rebuild or install is waiting for the
        // user's choice, and no failed install is waiting for another.
        s.rebuildPending = false;
        s.installPending = false;
        s.installRetryRequired = false;
        this._nodeRunning = true;
        s.blockSyncProgress = {
          replayedBlock: 0,
          validatingChunk: 0,
          pushingLedger: 0,
        };
        break;

      case 'node_socket_ready':
        s.nodeSocketWaitMs = event.waited_ms as number;
        s.nodeSilentSecs = null;
        break;

      case 'node_startup_status':
        s.nodeStartupPhase = event.phase as string;
        s.nodeSilentSecs = null;
        break;

      case 'node_silent':
        s.nodeSilentSecs = event.silent_secs as number;
        s.nodeSilenceEpisode += 1;
        break;

      case 'node_output_resumed':
        s.nodeSilentSecs = null;
        break;

      case 'node_block_sync_progress': {
        const kind = event.kind as string;
        const progress = event.progress as number;
        if (kind === 'replayedBlock') {
          s.blockSyncProgress.replayedBlock = progress;
        } else if (kind === 'validatingChunk') {
          s.blockSyncProgress.validatingChunk = progress;
        } else if (kind === 'pushingLedger') {
          s.blockSyncProgress.pushingLedger = progress;
        }
        break;
      }

      case 'node_force_killed':
        s.nodeForceKilled = true;
        break;

      case 'wallet_started':
        s.walletPid = event.pid as number;
        s.walletStartedAt = event.started_at_unix_ms as number;
        s.backendStopProgress = null;
        s.walletUnrecoverable = false;
        break;

      case 'wallet_ready':
        s.walletPort = event.port as number;
        s.walletReadyWaitMs = event.waited_ms as number;
        // Wallet ready implies chain data exists — set hasChain so loadingPhase
        // can progress past 'starting' when Electron restarts mid-session and
        // the watchdog skips re-emitting chain_status.
        s.hasChain = true;
        s.requestedRestart = null;
        this._walletReadyResolve?.(event.port as number);
        this._walletReadyResolve = null;
        this._walletReadyReject = null;
        break;

      case 'wallet_exited':
        s.lastWalletExitCode = event.code as number | null;
        s.lastWalletExitSignal = event.signal as string | null;
        break;

      case 'wallet_restarting':
        s.walletRestartCount = event.attempt as number;
        break;

      case 'wallet_unresponsive':
        s.lastWalletUnresponsive = {
          at: Date.now(),
          lastError: event.last_error as string,
          willRestart: event.will_restart === true,
        };
        if (event.will_restart === true) s.walletUnresponsiveRestarts += 1;
        break;

      case 'node_no_peers':
        s.lastNodeNoPeers = {
          at: Date.now(),
          trigger: event.trigger as string,
          willRestart: event.will_restart === true,
        };
        if (event.will_restart === true) s.nodeNoPeersRestarts += 1;
        break;

      case 'wallet_unrecoverable':
        s.walletUnrecoverable = true;
        s.requestedRestart = null;
        this._pendingRejection = 'wallet_unrecoverable';
        break;

      case 'node_unrecoverable':
        s.nodeUnrecoverable = true;
        s.requestedRestart = null;
        s.nodeSilentSecs = null;
        this._nodeRunning = false;
        break;

      case 'node_exited':
      case 'node_shutdown_ms':
        s.nodeSilentSecs = null;
        this._nodeRunning = false;
        break;

      case 'mithril_significantly_behind':
        s.mithrilSignificantlyBehind = {
          localImmutableCount: event.local_immutable_count as number,
          latestCertifiedImmutable: event.latest_certified_immutable as number,
        };
        break;

      case 'chain_damage':
        s.chainDamage = {
          kind: event.kind as ChainDamageKind,
          slot: (event.slot as number | null | undefined) ?? null,
          lastGoodSlot:
            (event.last_good_slot as number | null | undefined) ?? null,
          chunk: (event.chunk as number | null | undefined) ?? null,
          file: (event.file as string | null | undefined) ?? null,
          detectedAt: new Date().toISOString(),
        };
        s.lastChainDamage = s.chainDamage;
        s.nodeHeld = event.node_held === true;
        // A node restart the user asked for has stopped the old node, and
        // the watchdog holds back the new one.
        if (s.nodeHeld) s.requestedRestart = null;
        break;

      case 'wallet_db_damaged':
        // A repair asked for, its results and Not now are kept: the check
        // runs before every wallet start, and reports a file the repair
        // refused again.
        s.walletDbDamage = {
          ...(s.walletDbDamage ?? NO_WALLET_DB_DAMAGE),
          files: (event.files as Array<string> | undefined) ?? [],
        };
        break;

      case 'wallet_db_repair': {
        const results =
          (event.results as Array<WalletDbRepairResult> | undefined) ?? [];
        s.walletDbDamage = {
          ...(s.walletDbDamage ?? NO_WALLET_DB_DAMAGE),
          files: results
            .filter((result) => result.outcome !== 'repaired')
            .map((result) => result.file),
          repair: 'done',
          results,
          backupDir: (event.backup_dir as string | null | undefined) ?? null,
        };
        break;
      }

      case 'mithril_status':
        s.mithrilPhase = event.phase as string;
        // Only a download waits for the network.
        if (event.phase !== 'downloading' && event.phase !== 'verifying') {
          s.mithrilWaitingForNetwork = false;
        }
        // A Mithril run is starting, with no node or wallet running. The
        // damage a rebuild replaces is no longer current, and neither is a
        // process the watchdog gave up on before the run. One that keeps
        // crashing after the run is given up on again.
        if (event.phase === 'preparing') {
          s.chainDamage = null;
          s.nodeHeld = false;
          s.nodeUnrecoverable = false;
          s.walletUnrecoverable = false;
        }
        if (event.phase === 'completed') {
          s.lastErrorRebuild = false;
          s.rebuildPending = false;
          s.installPending = false;
          // Only a rebuild repairs the chain; a partial sync leaves the
          // detection in place. The watchdog says whether the pipeline was a
          // rebuild, including one it ran in place of a plain sync because an
          // earlier rebuild had deleted the chain and not finished.
          if (event.rebuild === true) s.lastChainDamage = null;
        }
        // A Mithril sync replaced the requested node restart.
        if (s.requestedRestart === 'node') s.requestedRestart = null;
        break;

      case 'mithril_progress':
        s.mithrilProgress = {
          filesDownloaded: event.files_downloaded as number,
          filesTotal: event.files_total as number,
          bytesDownloaded: event.bytes_downloaded as number,
          bytesTotal: event.bytes_total as number,
          secondsElapsed: event.seconds_elapsed as number,
          stepNum: event.step_num as number,
          totalSteps: event.total_steps as number,
          phase: event.phase as 'snapshot' | 'ledger',
        };
        break;

      case 'mithril_waiting_for_network':
        s.mithrilWaitingForNetwork = event.waiting === true;
        break;

      case 'mithril_error':
        s.mithrilPhase = 'error';
        s.mithrilErrorCount += 1;
        s.mithrilWaitingForNetwork = false;
        // A run refused before it prepares reports only this error, so the
        // error clears both unrecoverable flags as preparing does.
        s.nodeUnrecoverable = false;
        s.walletUnrecoverable = false;
        s.lastError = event.message as string;
        s.lastErrorCode = (event.code as string | undefined) ?? null;
        s.lastErrorRebuild = event.rebuild === true;
        // The Mithril run replaced the requested node restart, as it does
        // when it reports a phase. A run refused before it prepares reports
        // only this error.
        if (s.requestedRestart === 'node') s.requestedRestart = null;
        if (event.code === INSTALL_FAILED_CODE) {
          s.installRetryRequired = true;
          // A rebuild deletes the old chain before it installs, so its failed
          // install leaves the rebuild unfinished. Any other install leaves
          // itself unfinished, without having removed old chain data. As in
          // the watchdog's record, a rebuild that continues an unfinished
          // install stays an install.
          if (event.rebuild !== true) s.installPending = true;
          else if (!s.installPending) s.rebuildPending = true;
        }
        break;

      case 'error':
        s.lastError = event.message as string;
        s.lastErrorCode = null;
        break;

      case 'stopped':
        // Terminal: the backend is stopped and the watchdog exits next.
        this._watchdogStopped = true;
        this._nodeRunning = false;
        s.requestedRestart = null;
        s.nodeSilentSecs = null;
        s.mithrilWaitingForNetwork = false;
        if (this._installRequested && this._installResult === null) {
          // The installer starts next; wait for the watchdog's report on it.
          if (this._finishStop) {
            this._extendStopDeadline(INSTALLER_RESULT_TIMEOUT_MS);
          }
        } else {
          this._finishStop?.();
        }
        break;

      case 'update_installer_launched':
        this._installResult = { launched: true, message: null };
        this._finishStop?.();
        break;

      case 'update_installer_failed':
        this._installResult = {
          launched: false,
          message: event.message as string,
        };
        this._finishStop?.();
        break;

      case 'activate_window':
        // No state; index.ts brings the main window forward.
        break;

      case 'migrate_state_saved':
        // No state; BackendLifecycle deletes the migrated settings.
        break;

      case 'backend_stop_progress': {
        const progress: BackendStopProgress = {
          stage: event.stage as BackendStopProgress['stage'],
          elapsedMs: event.elapsed_ms as number,
          timeoutMs: event.timeout_ms as number,
        };
        s.backendStopProgress = progress;
        if (this._finishStop) {
          const remainingMs = Math.max(
            0,
            progress.timeoutMs - progress.elapsedMs
          );
          this._extendStopDeadline(remainingMs + STOP_MARGIN_MS);
        }
        break;
      }

      default:
        logger.debug('WatchdogManager: unhandled event type', { eventType });
        break;
    }

    // Dispatch to all registered handlers
    for (const handler of this.handlers) {
      try {
        handler(event);
      } catch (e) {
        logger.error('WatchdogManager: event handler threw', { error: e });
      }
    }
  }
}

export default WatchdogManager;
