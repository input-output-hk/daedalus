import { action, computed, observable, reaction, runInAction } from 'mobx';
import Store from './lib/Store';
import { logger } from '../utils/logging';
import { getCachedBackendStatusChannel } from '../ipc/backendStatusChannel';
import { getWalletConnectionChannel } from '../ipc/walletConnectionChannel';
import { mithrilCommandChannel } from '../ipc/mithrilCommandChannel';
import {
  mithrilProgressChannel,
  mithrilStatusChannel,
  walletPortChannel,
} from '../ipc/mithrilPushChannel';
import {
  nodeStartupStatusChannel,
  nodeBlockSyncProgressChannel,
  watchdogStoppedChannel,
  backendStopStatusChannel,
} from '../ipc/nodePushChannel';
import {
  validateChainStorageChannel,
  confirmChainStorageChannel,
} from '../ipc/chainStorageChannel';
import type {
  LoadingPhase,
  MithrilProgress,
  ChainStorageValidation,
  BackendStopProgress,
  ChainDamage,
  RequestedRestart,
  WalletDbDamage,
  WalletDbRepairView,
  WalletUnresponsive,
  NodeNoPeers,
} from '../../../common/types/watchdog.types';

// DEFINE CONSTANTS
const BACKEND_STATUS_POLL_INTERVAL = 2000; // ms

// The error a sync reports when installing the downloaded database failed
const INSTALL_FAILED_CODE = 'INSTALL_FAILED';
// Codes of the errors a rebuild reports when the chain storage location itself
// is the problem; repeating the rebuild there fails the same way.
const LOCATION_ERROR_CODES = ['INVALID_CHAIN_PATH', 'CHAIN_DIR_OTHER_NETWORK'];
// Mithril phases in which no pipeline runs: its end, or its error
const IDLE_MITHRIL_PHASES = ['completed', 'cancelled', 'error'];
// Codes of the errors that the user can resolve in the location or by
// choosing another one, so the error view offers both
const LOCATION_CHOICE_CODES = [
  'INSUFFICIENT_SPACE',
  'CHAIN_DIR_NOT_REPLACEABLE',
];
// END CONSTANTS

export default class BackendStore extends Store {
  // Poll interval handle
  // @ts-ignore ts-migrate(2304) FIXME: Cannot find name 'IntervalID'.
  _backendStatusPollingInterval: IntervalID | null | undefined = null;

  // Observable state — populated from WatchdogState poll
  @observable watchdogPid = 0;
  @observable nodePid = 0;
  @observable walletPid = 0;
  @observable nodeStartedAt: number | null = null;
  @observable walletStartedAt: number | null = null;
  @observable walletRestartCount = 0;
  @observable walletPort: number | null = null;
  @observable hasChain: boolean | null = null;
  // Whether the watchdog's configuration has a Mithril block; null until
  // the watchdog says
  @observable mithrilAvailable: boolean | null = null;
  @observable nodeStartupPhase: string | null = null;
  @observable blockSyncProgress = {
    replayedBlock: 0,
    validatingChunk: 0,
    pushingLedger: 0,
  };
  @observable mithrilPhase: string | null = null;
  @observable mithrilProgress: MithrilProgress | null = null;
  // A Mithril download has stalled and the watchdog cannot reach the
  // aggregator; the download continues when the network returns
  @observable mithrilWaitingForNetwork = false;
  @observable lastError: string | null = null;
  // The code of the Mithril error that set lastError, e.g. PROBE_FAILED
  @observable lastErrorCode: string | null = null;
  // How many Mithril errors main has received, as of the last poll
  @observable mithrilErrorCount = 0;
  // Set when a rebuild or ledger replay is sent, to the Mithril error count
  // and node start of that moment, and null otherwise. Until the watchdog
  // reports a phase, a later error, or a new node, the view shows preparing in place
  // of the error it replaces.
  @observable _mithrilStartingAfter: {
    errorCount: number;
    nodeStartedAt: number | null;
  } | null = null;
  // True when the Mithril error came from a rebuild of the chain data
  @observable lastErrorRebuild = false;
  // True when a confirmed rebuild has not finished, e.g. Daedalus was closed
  // after the chain data was deleted; the location is already decided
  @observable rebuildPending = false;
  // True when a Mithril install began changing the chain data and did not
  // finish, e.g. Daedalus was closed during a first download's install; the
  // location is already decided, and no old chain data was removed
  @observable installPending = false;
  // True after a Mithril install failed part-way: the watchdog starts no node
  // until a Mithril sync installs a database, so only Retry is offered
  @observable installRetryRequired = false;
  // The last hole in the chain database the watchdog detected
  @observable chainDamage: ChainDamage | null = null;
  // The last detection of the session, which Diagnostics shows; it outlives
  // chainDamage, and clears only when the chain it was found in is gone or a
  // rebuild has replaced it
  @observable lastChainDamage: ChainDamage | null = null;
  // True when the watchdog found chainDamage before starting the node, or
  // stopped the node because of it, and does not start it, so no node runs
  // behind the damaged data screen
  @observable nodeHeld = false;
  @observable walletUnrecoverable = false;
  @observable nodeUnrecoverable = false;
  // Seconds the starting node has written no output, once the watchdog
  // reports the silence; null while it writes
  @observable nodeSilentSecs: number | null = null;
  // Counts the silences reported; Keep waiting hides the prompt until the
  // next one
  @observable nodeSilenceEpisode = 0;
  // The silence whose prompt the user dismissed. Main keeps it as well, so
  // the poll restores it after a reload of the window.
  @observable _dismissedSilenceEpisode = 0;
  @observable nodeSocketWaitMs: number | null = null;
  @observable walletReadyWaitMs: number | null = null;
  @observable nodeForceKilled = false;
  @observable lastWalletExitCode: number | null = null;
  @observable lastWalletExitSignal: string | null = null;
  @observable walletUnresponsiveRestarts = 0;
  @observable lastWalletUnresponsive: WalletUnresponsive | null = null;
  @observable nodeNoPeersRestarts = 0;
  @observable lastNodeNoPeers: NodeNoPeers | null = null;
  @observable mithrilSignificantlyBehind: {
    localImmutableCount: number;
    latestCertifiedImmutable: number;
  } | null = null;
  @observable _mithrilPromptDismissed = false;
  // Set by "Not now" on the chain-damaged screen; lasts until the app
  // restarts. Main keeps it as well, so the poll restores it after a reload
  // of the window.
  @observable _chainDamageDismissed = false;
  // Wallet databases an older Daedalus changed so that they cannot be
  // opened, and the state of their repair
  @observable walletDbDamage: WalletDbDamage | null = null;
  // Set by "Back up and repair" until the poll reports the request, so the
  // repair shows at once
  @observable _walletDbRepairRequested = false;
  // Set by "Not now" or "Continue" on the wallet repair screen until the poll
  // reports it; main keeps it until Daedalus restarts
  @observable _walletDbDismissed = false;
  // Set from the Mithril error view to choose another chain storage location;
  // the picker shows until a location is confirmed
  @observable _chainStoragePickerRequested = false;
  // A location confirmed on that picker after a failed or refused rebuild, or
  // after a sync refused beside existing blockchain data. It is not applied
  // yet: it goes to the watchdog together with the rebuild, once the rebuild
  // confirmation is confirmed. customPath null is the default location.
  @observable _pendingChainPath: { customPath: string | null } | null = null;
  // Set by Retry after a partial sync failed to install; the rebuild
  // confirmation shows in place of the error until it is confirmed or left
  @observable _rebuildConfirmationRequested = false;
  // Set by the error view's secondary action after a rebuild removed the chain
  // data, so the bootstrap decision shows instead of the error; cleared when
  // the Mithril phase moves on
  @observable _mithrilErrorDismissed = false;
  @observable _probeHasFired = false;
  // Daedalus is quitting
  @observable isStopping = false;
  // Latest progress of a backend stop, for quit or a requested restart
  @observable backendStopProgress: BackendStopProgress | null = null;
  // A restart the user asked for, until it has stopped the process
  @observable requestedRestart: RequestedRestart | null = null;
  // Chain storage paths (from BackendLifecycle, included in state poll)
  @observable defaultChainPath: string | null = null;
  @observable customChainPath: string | null = null;
  // The configured storage folder's validation when its chain subdirectory
  // holds another network's database, which the watchdog will neither start
  // the node on nor change; null otherwise
  @observable customChainPathValidation: ChainStorageValidation | null = null;
  // Runtime overrides (from watchdog-state.json via watchdog_started event)
  @observable nodeExtraArgs: string[] = [];
  // True once user has confirmed their chain storage location this session;
  // survives watchdog restarts so we skip the picker on the second chain_status.
  @observable chainPathConfirmed = false;

  // The port the API client is configured for, and a count of the pushes that
  // configured it, so a request answered after a newer push is dropped.
  _configuredWalletPort: number | null = null;
  _walletPushCount = 0;
  _walletConnectionRequestPending = false;

  setup() {
    // ========== POLL INTERVAL =========== //
    this._backendStatusPollingInterval = setInterval(
      this._pollBackendStatus,
      BACKEND_STATUS_POLL_INTERVAL
    );

    // ========== PUSH CHANNEL LISTENERS =========== //
    mithrilProgressChannel.onReceive(this._onMithrilProgress);
    mithrilStatusChannel.onReceive(this._onMithrilStatus);
    walletPortChannel.onReceive(this._onWalletPort);
    nodeStartupStatusChannel.onReceive(this._onNodeStartupStatus);
    nodeBlockSyncProgressChannel.onReceive(this._onNodeBlockSyncProgress);
    watchdogStoppedChannel.onReceive(this._onWatchdogStopped);
    backendStopStatusChannel.onReceive(this._onBackendStopStatus);

    // The push may have been sent before this listener existed.
    this._syncWalletConnection(true);

    // ========== ACTION LISTENERS =========== //
    this.actions.networkStatus.restartNode.listen(this._restartNode);
    this.actions.networkStatus.restartWallet.listen(this._restartWallet);

    // ========== MOBX REACTIONS =========== //
    // Fire probeMithril() exactly once when nodeStartedAt transitions from null to non-null.
    const disposeProbeReaction = reaction(
      () => this.nodeStartedAt,
      (nodeStartedAt) => {
        if (nodeStartedAt !== null && !this._probeHasFired) {
          this.probeMithril();
          runInAction('set _probeHasFired', () => {
            this._probeHasFired = true;
          });
          disposeProbeReaction();
        }
      }
    );
  }

  teardown() {
    super.teardown();
    if (this._backendStatusPollingInterval) {
      clearInterval(this._backendStatusPollingInterval);
      this._backendStatusPollingInterval = null;
    }
  }

  // =============== POLL HANDLER ===============
  @action
  _pollBackendStatus = async () => {
    try {
      const state = await getCachedBackendStatusChannel.request();
      if (!state) return;
      runInAction('update WatchdogState from poll', () => {
        this.watchdogPid = state.watchdogPid;
        this.nodePid = state.nodePid;
        this.walletPid = state.walletPid;
        this.nodeStartedAt = state.nodeStartedAt;
        this.walletStartedAt = state.walletStartedAt;
        this.walletRestartCount = state.walletRestartCount;
        this.walletPort = state.walletPort;
        this.hasChain = state.hasChain;
        this.mithrilAvailable = state.mithrilAvailable;
        this.nodeStartupPhase = state.nodeStartupPhase;
        this.blockSyncProgress = { ...state.blockSyncProgress };
        this.mithrilPhase = state.mithrilPhase;
        if (state.mithrilPhase !== 'error') {
          this._mithrilErrorDismissed = false;
          this._rebuildConfirmationRequested = false;
          this._pendingChainPath = null;
        }
        this.mithrilProgress = state.mithrilProgress;
        this.mithrilWaitingForNetwork = state.mithrilWaitingForNetwork ?? false;
        this.lastError = state.lastError;
        this.lastErrorCode = state.lastErrorCode ?? null;
        this.mithrilErrorCount = state.mithrilErrorCount ?? 0;
        // A poll answered before main had the rebuild still reports the old
        // state, so only a phase of a run, a later error or a later node
        // start ends the wait. The watchdog starts the node in place of the
        // run on a network without Mithril.
        const starting = this._mithrilStartingAfter;
        if (
          starting !== null &&
          (this.mithrilErrorCount > starting.errorCount ||
            (state.nodeStartedAt != null &&
              state.nodeStartedAt !== starting.nodeStartedAt) ||
            (state.mithrilPhase != null &&
              !IDLE_MITHRIL_PHASES.includes(state.mithrilPhase)))
        ) {
          this._mithrilStartingAfter = null;
        }
        this.lastErrorRebuild = state.lastErrorRebuild ?? false;
        this.rebuildPending = state.rebuildPending ?? false;
        this.installPending = state.installPending ?? false;
        this.installRetryRequired = state.installRetryRequired ?? false;
        this.chainDamage = state.chainDamage ?? null;
        this.lastChainDamage = state.lastChainDamage ?? null;
        this.nodeHeld = state.nodeHeld ?? false;
        this.walletUnrecoverable = state.walletUnrecoverable;
        this.nodeUnrecoverable = state.nodeUnrecoverable ?? false;
        this.nodeSilentSecs = state.nodeSilentSecs ?? null;
        this.nodeSilenceEpisode = state.nodeSilenceEpisode ?? 0;
        // A dismissal not yet reported back by main stays in effect
        this._chainDamageDismissed =
          this._chainDamageDismissed || state.chainDamageDismissed === true;
        this.walletDbDamage = state.walletDbDamage ?? null;
        this._dismissedSilenceEpisode = Math.max(
          this._dismissedSilenceEpisode,
          state.dismissedSilenceEpisode ?? 0
        );
        this.nodeSocketWaitMs = state.nodeSocketWaitMs;
        this.walletReadyWaitMs = state.walletReadyWaitMs;
        this.nodeForceKilled = state.nodeForceKilled;
        this.lastWalletExitCode = state.lastWalletExitCode;
        this.lastWalletExitSignal = state.lastWalletExitSignal;
        this.walletUnresponsiveRestarts = state.walletUnresponsiveRestarts ?? 0;
        this.lastWalletUnresponsive = state.lastWalletUnresponsive ?? null;
        this.nodeNoPeersRestarts = state.nodeNoPeersRestarts ?? 0;
        this.lastNodeNoPeers = state.lastNodeNoPeers ?? null;
        if (!this._mithrilPromptDismissed) {
          this.mithrilSignificantlyBehind = state.mithrilSignificantlyBehind;
        }
        this.defaultChainPath = state.defaultChainPath;
        this.customChainPath = state.customChainPath;
        this.nodeExtraArgs = state.nodeExtraArgs ?? [];
        if (state.shutdownRequested) {
          this.isStopping = true;
        }
        this.backendStopProgress = state.backendStopProgress;
        this.requestedRestart = state.requestedRestart ?? null;
      });
    } catch (error) {} // eslint-disable-line
    await this._syncWalletConnection();
  };

  // Asks main for the wallet connection when the API client is not configured
  // for the port the wallet reported (or at setup, before any port is known),
  // and configures it from the answer.
  _syncWalletConnection = async (atSetup = false): Promise<void> => {
    const port = this.walletPort;
    if (
      this._walletConnectionRequestPending ||
      (!atSetup && port == null) ||
      (port != null && port === this._configuredWalletPort)
    ) {
      return;
    }
    this._walletConnectionRequestPending = true;
    const pushCount = this._walletPushCount;
    try {
      const connection = await getWalletConnectionChannel.request();
      if (connection && pushCount === this._walletPushCount) {
        this._configureWalletConnection(connection);
      }
    } catch (error) {} // eslint-disable-line
    this._walletConnectionRequestPending = false;
  };

  _configureWalletConnection = (connection: {
    port: number;
    ca: number[];
    cert: number[];
    key: number[];
  }): void => {
    runInAction('update walletPort from wallet connection', () => {
      this.walletPort = connection.port;
    });
    // Reconfigure AdaApi so it connects to the correct port with the right TLS certs.
    this.api.ada.setRequestConfig({
      hostname: '127.0.0.1',
      port: connection.port,
      ca: Uint8Array.from(connection.ca),
      cert: Uint8Array.from(connection.cert),
      key: Uint8Array.from(connection.key),
    });
    this._configuredWalletPort = connection.port;
  };

  // =============== PUSH HANDLERS ===============
  @action
  _onMithrilProgress = async (progress: MithrilProgress): Promise<void> => {
    runInAction('update mithrilProgress', () => {
      this.mithrilProgress = progress;
    });
  };

  @action
  _onMithrilStatus = async (event: { phase: string }): Promise<void> => {
    runInAction('update mithrilPhase', () => {
      this.mithrilPhase = event.phase;
      // The watchdog runs the rebuild that was starting, or another run
      this._mithrilStartingAfter = null;
      if (event.phase !== 'error') this._mithrilErrorDismissed = false;
      // Main clears both unrecoverable flags when a Mithril run starts;
      // clearing them here as well shows the Mithril progress without
      // waiting for the next poll.
      if (event.phase === 'preparing') {
        this.nodeUnrecoverable = false;
        this.walletUnrecoverable = false;
      }
    });
  };

  @action
  _onWalletPort = async (event: {
    port: number;
    ca: number[];
    cert: number[];
    key: number[];
  }): Promise<void> => {
    this._walletPushCount += 1;
    this._configureWalletConnection(event);
  };

  @action
  _onNodeStartupStatus = async (event: { phase: string }): Promise<void> => {
    runInAction('update nodeStartupPhase from push', () => {
      // Node is starting up — the old wallet port is no longer valid. Clearing
      // it immediately forces loadingPhase to 'node-starting' so the startup
      // progress screen shows without waiting for the 2-second poll cycle.
      this.walletPort = null;
      this.nodeStartupPhase = event.phase;
    });
  };

  @action
  _onNodeBlockSyncProgress = async (event: {
    kind: string;
    progress: number;
  }): Promise<void> => {
    runInAction('update blockSyncProgress from push', () => {
      const { kind, progress } = event;
      if (kind === 'replayedBlock') {
        this.blockSyncProgress.replayedBlock = progress;
      } else if (kind === 'validatingChunk') {
        this.blockSyncProgress.validatingChunk = progress;
      } else if (kind === 'pushingLedger') {
        this.blockSyncProgress.pushingLedger = progress;
      }
    });
  };

  @action
  _onWatchdogStopped = async (): Promise<void> => {
    runInAction('set isStopping on watchdog stopped', () => {
      this.isStopping = true;
    });
  };

  @action
  _onBackendStopStatus = async (event: {
    quitting: boolean;
    restart: RequestedRestart | null;
    progress: BackendStopProgress | null;
  }): Promise<void> => {
    runInAction('update backend stop status from push', () => {
      if (event.quitting) {
        this.isStopping = true;
      }
      this.requestedRestart = event.restart;
      this.backendStopProgress = event.progress;
    });
  };

  // =============== COMPUTED ===============
  @computed
  get mithrilPromptDismissed(): boolean {
    return this._mithrilPromptDismissed;
  }

  // The node has written nothing for a while as it starts, and the user has
  // not chosen to keep waiting through this silence
  @computed
  get showNodeSilencePrompt(): boolean {
    return (
      this.nodeSilentSecs !== null &&
      this.nodeSilenceEpisode !== this._dismissedSilenceEpisode &&
      this.loadingPhase === 'node-starting'
    );
  }

  // The wallet repair screen to show, if any: the offer while damaged wallet
  // databases are reported, the repair once it is asked for, then its
  // results, until "Not now" or "Continue"
  @computed
  get walletDbRepairView(): WalletDbRepairView | null {
    const damage = this.walletDbDamage;
    if (this._walletDbDismissed || damage?.dismissed) return null;
    if (damage?.repair === 'done') return 'done';
    if (damage?.repair === 'requested' || this._walletDbRepairRequested) {
      return 'repairing';
    }
    return damage != null && damage.files.length > 0 ? 'offer' : null;
  }

  // The Mithril error is one the user can resolve by choosing another
  // chain storage location as well as by retrying
  @computed
  get canChooseAnotherLocation(): boolean {
    return (
      this.lastErrorCode != null &&
      LOCATION_CHOICE_CODES.includes(this.lastErrorCode)
    );
  }

  // The location picker was asked for from the Mithril error view, as a step
  // of a sync or a rebuild, rather than shown for a first run
  @computed
  get chainStoragePickerRequested(): boolean {
    return this._chainStoragePickerRequested;
  }

  // A rebuild or replay was sent and the watchdog has not reported it yet
  @computed
  get mithrilStarting(): boolean {
    return this._mithrilStartingAfter !== null;
  }

  // The location the pending rebuild confirmation is for, when one was picked
  @computed
  get pendingChainLocation(): string | null {
    if (this._pendingChainPath == null) return null;
    return this._pendingChainPath.customPath ?? this.defaultChainPath;
  }

  // A Mithril pipeline is running, or has failed and shows its error
  @computed
  get _mithrilActive(): boolean {
    const phase = this._shownMithrilPhase;
    return phase !== null && phase !== 'completed' && phase !== 'cancelled';
  }

  // The Mithril view keeps its place over the damaged data screen: a running
  // pipeline, or the error of a rebuild, whose Retry repeats the rebuild. The
  // error of any other sync gives way, because that sync does not repair the
  // damage and its Retry would run it again.
  @computed
  get _mithrilOutranksDamage(): boolean {
    if (this._shownMithrilPhase === 'error') return this.lastErrorRebuild;
    return this._mithrilActive;
  }

  // The Mithril phase the loading screens go by: a rebuild that is starting
  // counts as preparing, and a dismissed error counts as no Mithril run
  @computed
  get _shownMithrilPhase(): string | null {
    if (this.mithrilStarting) return 'preparing';
    return this._mithrilErrorDismissed && this.mithrilPhase === 'error'
      ? null
      : this.mithrilPhase;
  }

  @computed
  get loadingPhase(): LoadingPhase {
    // Daedalus is quitting: the backend is being stopped, whatever state it
    // was in before
    if (this.isStopping) {
      return 'stopping';
    }
    // The chain database has a hole: offer the rebuild before anything else,
    // including a ready wallet. A running Mithril pipeline keeps the screen,
    // and so does the error of a rebuild. When the watchdog holds the node
    // back, no node runs behind the screen, so an earlier Not now does not
    // hide it.
    if (
      this.chainDamage !== null &&
      (this.nodeHeld || !this._chainDamageDismissed) &&
      !this._mithrilOutranksDamage
    ) {
      return 'chain-damaged';
    }
    // Wallet databases an older Daedalus changed: the offer to repair them,
    // and its results, over a ready wallet as well. A running Mithril
    // pipeline keeps its screen. The repair while it runs is further down.
    if (
      (this.walletDbRepairView === 'offer' ||
        this.walletDbRepairView === 'done') &&
      !this._mithrilActive
    ) {
      return 'wallet-db-damaged';
    }
    // Retry after a rebuild failed on the storage location: pick another one
    if (this._chainStoragePickerRequested) {
      return 'chain-storage-setup';
    }
    // Unrecoverable error takes top priority
    if (this.walletUnrecoverable || this.nodeUnrecoverable) {
      return 'error';
    }
    // A restart the user asked for: the process is stopping, or for a wallet
    // restart, starting again. A node restart continues with the startup
    // phases below once the new node has started.
    if (this.requestedRestart !== null) {
      return 'stopping';
    }
    // No chain_status received yet
    if (this.hasChain === null) {
      return 'starting';
    }
    // chain_status { has_chain: false } — show storage picker first, then decision
    if (
      this.hasChain === false &&
      (this._shownMithrilPhase === null ||
        this._shownMithrilPhase === 'cancelled')
    ) {
      return this.chainPathConfirmed ||
        this.rebuildPending ||
        this.installPending
        ? 'bootstrap-decision'
        : 'chain-storage-setup';
    }
    // Mithril sync is in progress (phase non-null, not yet completed or cancelled)
    if (this._mithrilActive) {
      return 'mithril-syncing';
    }
    // Wallet not yet ready
    if (this.walletPort === null) {
      return 'node-starting';
    }
    // The repair runs while Cardano wallet is stopped. Its screen offers
    // nothing to do, so every state above wins over it: a node that exits
    // meanwhile shows its error and Retry, or its start, instead.
    if (this.walletDbRepairView === 'repairing') {
      return 'wallet-db-damaged';
    }
    // Wallet ready
    return 'ready';
  }

  // Mithril sync, partial sync and rebuild are offered unless the watchdog
  // said its configuration has no Mithril block. Without one it runs none of
  // them: it ignores the request while it waits for the user's choice, and
  // while the node runs it only stops the node and the wallet and starts
  // them again.
  @computed
  get offersMithril(): boolean {
    return this.mithrilAvailable !== false;
  }

  // =============== ACTIONS ===============
  @action
  startMithril = () => {
    if (!this.offersMithril) return;
    this._mithrilErrorDismissed = false;
    mithrilCommandChannel.send({ cmd: 'start_mithril' });
  };

  @action
  startMithrilForce = () => {
    if (!this.offersMithril) return;
    this._mithrilErrorDismissed = false;
    mithrilCommandChannel.send({ cmd: 'start_mithril', force: true });
  };

  // Deletes the chain database and downloads a verified copy with Mithril.
  // The rebuild targets the chain location in use, or the one picked for it,
  // so that location counts as confirmed: if the rebuild fails and the
  // watchdog reports no chain, the bootstrap decision follows without the
  // location picker. A picked location and the rebuild go in one request:
  // main sends the location change and the rebuild back to back, so the
  // watchdog never starts a node on the new location before the rebuild.
  //
  // The Mithril view shows the rebuild preparing from here on. The watchdog
  // may first stop the node, for up to its stop timeout, and the error the
  // rebuild replaces is no longer current.
  @action
  rebuildChain = () => {
    if (!this.offersMithril) return;
    const picked = this._pendingChainPath;
    this.chainPathConfirmed = true;
    this._pendingChainPath = null;
    this._rebuildConfirmationRequested = false;
    this._mithrilErrorDismissed = false;
    this._mithrilStartingAfter = {
      errorCount: this.mithrilErrorCount,
      nodeStartedAt: this.nodeStartedAt,
    };
    if (picked != null) {
      confirmChainStorageChannel
        .request({ customPath: picked.customPath, rebuild: true })
        .catch((error) => {
          logger.error('BackendStore: the rebuild in another location failed', {
            error: String(error),
          });
          runInAction('end the rebuild that did not start', () => {
            this._mithrilStartingAfter = null;
          });
        });
    } else {
      mithrilCommandChannel.send({ cmd: 'start_mithril', wipe_chain: true });
    }
    // The logger sends its arguments over IPC, which cannot clone a MobX
    // observable, so only plain values go in.
    logger.info('BackendStore: rebuilding the chain database', {
      kind: this.chainDamage?.kind ?? null,
      slot: this.chainDamage?.slot ?? null,
    });
  };

  // Retry on the Mithril error view. After a failed or refused rebuild it
  // repeats the rebuild, since the chain data may already be gone and a plain
  // sync would not replace what is left; when the storage location caused the
  // failure it asks for another location, which leads to the rebuild
  // confirmation for that location. A partial sync that failed to
  // install leaves the chain partly replaced, and the watchdog waits for
  // another sync that a plain Retry usually finds nothing to download for, so
  // Retry asks to confirm a rebuild. Otherwise it runs Mithril again.
  @action
  retryMithril = () => {
    if (!this.lastErrorRebuild) {
      if (this.lastErrorCode === INSTALL_FAILED_CODE) {
        this._rebuildConfirmationRequested = true;
      } else {
        this.startMithril();
      }
    } else if (
      this.lastErrorCode != null &&
      LOCATION_ERROR_CODES.includes(this.lastErrorCode)
    ) {
      this._chainStoragePickerRequested = true;
    } else {
      this.rebuildChain();
    }
  };

  // "Choose another location" on the Mithril error view
  @action
  chooseAnotherLocation = () => {
    this._chainStoragePickerRequested = true;
  };

  // "Back" on the rebuild confirmation that follows a failed install or a
  // picked location: the Mithril error view shows again, and a picked
  // location is dropped without being applied
  @action
  cancelRebuildConfirmation = () => {
    this._rebuildConfirmationRequested = false;
    this._pendingChainPath = null;
  };

  // "Not now" on the chain-damaged screen; the screen stays hidden until the
  // app restarts, and Diagnostics keeps the detection. Main records it, so a
  // reload of the window does not show the screen again.
  @action
  dismissChainDamage = () => {
    this._chainDamageDismissed = true;
    mithrilCommandChannel.send({ cmd: 'dismiss_chain_damage' });
  };

  // "Back up and repair" on the wallet repair screen. The watchdog stops
  // Cardano wallet, backs up and repairs the files, and starts it again. It
  // is sent once: a second repair would find nothing left to repair and
  // replace the results of the first.
  @action
  repairWalletDatabases = () => {
    if (this._walletDbRepairRequested) return;
    this._walletDbRepairRequested = true;
    mithrilCommandChannel.send({ cmd: 'repair_wallet_databases' });
  };

  // "Not now" on the offer, or "Continue" after the results: the screen stays
  // hidden until Daedalus restarts. Main records it, so a reload of the
  // window does not show it again.
  @action
  dismissWalletDbDamage = () => {
    this._walletDbDismissed = true;
    mithrilCommandChannel.send({ cmd: 'dismiss_wallet_db_damage' });
  };

  @action
  replayMithrilLedger = () => {
    if (this._mithrilStartingAfter !== null) return;
    this._mithrilStartingAfter = {
      errorCount: this.mithrilErrorCount,
      nodeStartedAt: this.nodeStartedAt,
    };
    mithrilCommandChannel.send({ cmd: 'replay_mithril_ledger' });
  };

  @action
  startNode = () => {
    // The watchdog clears the Mithril phase when it gets the command; hiding
    // the error now keeps it off the screen until the next poll shows that.
    this._mithrilErrorDismissed = true;
    mithrilCommandChannel.send({ cmd: 'start_node' });
  };

  // Secondary action of the Mithril error view after a rebuild removed the
  // chain data: back to the choice between Mithril and a sync from genesis
  @action
  showBootstrapDecision = () => {
    this._mithrilErrorDismissed = true;
  };

  @action
  cancelMithril = () => {
    mithrilCommandChannel.send({ cmd: 'cancel_mithril' });
  };

  @action
  probeMithril = () => {
    mithrilCommandChannel.send({ cmd: 'probe_mithril' });
  };

  _restartNode = () => {
    mithrilCommandChannel.send({ cmd: 'restart_node' });
  };

  // "Restart Cardano node" on the silence prompt
  @action
  restartSilentNode = () => {
    this._dismissSilence();
    this._restartNode();
  };

  // "Keep waiting" on the silence prompt: hidden until the next silence
  @action
  keepWaitingForNode = () => {
    this._dismissSilence();
  };

  // Hides the prompt for the current silence at once, and has main record
  // it, so a reload of the window does not show it again
  _dismissSilence() {
    const episode = this.nodeSilenceEpisode;
    this._dismissedSilenceEpisode = episode;
    mithrilCommandChannel.send({ cmd: 'dismiss_node_silence', episode });
  }

  _restartWallet = () => {
    mithrilCommandChannel.send({ cmd: 'restart_wallet' });
  };

  // Retries after the watchdog has given up on a process that kept crashing:
  // the wallet alone when only the wallet failed, otherwise node and wallet.
  retryBackend = () => {
    mithrilCommandChannel.send({
      cmd:
        this.walletUnrecoverable && !this.nodeUnrecoverable
          ? 'restart_wallet'
          : 'restart_node',
    });
  };

  // =============== CHAIN STORAGE ACTIONS ===============

  validateChainStorageDirectory = async (
    path: string
  ): Promise<ChainStorageValidation> => {
    return validateChainStorageChannel.request({ path });
  };

  // Checks the configured storage folder when the picker is shown. A folder
  // was accepted when it was picked, but another network's Daedalus can write
  // its database there later, and a folder picked before such folders were
  // refused can hold one. Only that case is recorded: the watchdog refuses
  // such a database, so the picker must not offer to continue with it.
  checkCustomChainPath = async (): Promise<void> => {
    const path = this.customChainPath;
    let validation: ChainStorageValidation | null = null;
    try {
      validation =
        path == null
          ? null
          : await validateChainStorageChannel.request({ path });
    } catch {
      validation = null;
    }
    runInAction('set customChainPathValidation', () => {
      this.customChainPathValidation =
        validation != null &&
        validation.reason === 'chain-subdirectory-other-network'
          ? validation
          : null;
    });
  };

  // A location picked after a failed or refused rebuild, or after a sync that
  // was refused beside existing blockchain data, is held for the rebuild
  // confirmation instead of being applied: applied now, it would make the
  // watchdog start a node there before the user chose the rebuild, and the
  // node would sync from genesis in a location that holds no blockchain data.
  get _holdsPickedLocation(): boolean {
    return (
      this._chainStoragePickerRequested &&
      (this.lastErrorRebuild || this.hasChain === true)
    );
  }

  // The location picker shows on the way to a rebuild, which deletes any
  // blockchain data in the location picked, so it must not say that data
  // found there will be reused
  @computed
  get locationPickerForRebuild(): boolean {
    return this._holdsPickedLocation;
  }

  @action
  setChainStorageDirectory = async (
    customPath: string | null
  ): Promise<ChainStorageValidation | null> => {
    if (this._holdsPickedLocation) {
      this._pendingChainPath = { customPath };
      this.chainPathConfirmed = true;
      return null;
    }
    await confirmChainStorageChannel.request({ customPath });
    runInAction('set chainPathConfirmed after setChainStorageDirectory', () => {
      this.chainPathConfirmed = true;
      this._confirmPickedLocation();
    });
    return null;
  };

  @action
  resetChainStorageDirectory =
    async (): Promise<ChainStorageValidation | null> => {
      if (this._holdsPickedLocation) {
        this._pendingChainPath = { customPath: null };
        this.chainPathConfirmed = true;
        return null;
      }
      await confirmChainStorageChannel.request({ customPath: null });
      runInAction(
        'set chainPathConfirmed after resetChainStorageDirectory',
        () => {
          this.chainPathConfirmed = true;
          this._confirmPickedLocation();
        }
      );
      return null;
    };

  @action
  confirmStorageLocation = () => {
    runInAction('set chainPathConfirmed', () => {
      this.chainPathConfirmed = true;
      this._confirmPickedLocation();
    });
  };

  // A location was confirmed on the picker the Mithril error view asked for.
  // After a failed or refused rebuild, or a sync refused beside existing
  // blockchain data, the rebuild confirmation follows, for the picked location
  // if one was picked. Otherwise the error view returns.
  _confirmPickedLocation() {
    if (this._holdsPickedLocation) {
      this._rebuildConfirmationRequested = true;
    }
    this._chainStoragePickerRequested = false;
  }

  @action
  dismissMithrilPrompt = () => {
    runInAction('dismiss mithril prompt', () => {
      this._mithrilPromptDismissed = true;
      this.mithrilSignificantlyBehind = null;
    });
  };
}
