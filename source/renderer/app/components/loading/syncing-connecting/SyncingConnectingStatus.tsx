import classNames from 'classnames';
import React, { Component } from 'react';
import { defineMessages, FormattedHTMLMessage, intlShape } from 'react-intl';
import {
  BlockSyncType,
  NodeStartupPhase,
} from '../../../../../common/types/cardano-node.types';
import type {
  BackendStopProgress,
  CardanoNodeState,
} from '../../../../../common/types/watchdog.types';
import { CardanoNodeStates } from '../../../../../common/types/watchdog.types';
import styles from './SyncingConnectingStatus.scss';
import SyncingProgress from './SyncingProgress';

const NODE_STARTUP_PHASE_LABELS: Record<NodeStartupPhase, string> = {
  openingChainDb: 'Opening Chain DB',
  openingImmutableDb: 'Opening Immutable DB',
  openedImmutableDb: 'Immutable DB ready',
  openingVolatileDb: 'Opening Volatile DB',
  openedVolatileDb: 'Volatile DB ready',
  openingLedgerDb: 'Opening Ledger DB',
  replayingLedger: 'Replaying ledger from genesis',
  openedLedgerDb: 'Ledger DB ready',
  chainDbReady: 'Chain DB ready',
};

const messages = defineMessages({
  starting: {
    id: 'loading.screen.startingCardanoMessage',
    defaultMessage: '!!!Starting Cardano node',
    description: 'Message "Starting Cardano node" on the loading screen.',
  },
  startingDescription: {
    id: 'loading.screen.startingCardanoDescription',
    defaultMessage:
      '!!!This process validates the integrity of local blockchain data.',
    description: 'Message "Starting Cardano node" on the loading screen.',
  },
  startingWallet: {
    id: 'loading.screen.startingCardanoWalletMessage',
    defaultMessage: '!!!Starting Cardano wallet',
    description:
      'Heading on the loading screen after the blockchain data is ready, while the wallet service starts.',
  },
  startingWalletDescription: {
    id: 'loading.screen.startingCardanoWalletDescription',
    defaultMessage:
      '!!!The blockchain data is ready. Daedalus is starting the wallet service that opens your wallets.',
    description:
      'Text under the "Starting Cardano wallet" heading on the loading screen.',
  },
  stopping: {
    id: 'loading.screen.stoppingCardanoMessage',
    defaultMessage: '!!!Stopping Cardano node',
    description: 'Message "Stopping Cardano node" on the loading screen.',
  },
  stoppingDescription: {
    id: 'loading.screen.stoppingCardanoDescription',
    defaultMessage:
      '!!!This process updates the databases and could take several minutes.<br />To preserve data integrity, please wait until this process is complete.',
    description: 'Message "Stopping Cardano node" on the loading screen.',
  },
  stopped: {
    id: 'loading.screen.stoppedCardanoMessage',
    defaultMessage: '!!!Cardano node stopped',
    description: 'Message "Cardano node stopped" on the loading screen.',
  },
  updating: {
    id: 'loading.screen.updatingCardanoMessage',
    defaultMessage: '!!!Updating Cardano node',
    description: 'Message "Updating Cardano node" on the loading screen.',
  },
  updated: {
    id: 'loading.screen.updatedCardanoMessage',
    defaultMessage: '!!!Cardano node updated',
    description: 'Message "Cardano node updated" on the loading screen.',
  },
  crashed: {
    id: 'loading.screen.crashedCardanoMessage',
    defaultMessage: '!!!Cardano node crashed',
    description: 'Message "Cardano node crashed" on the loading screen.',
  },
  unrecoverableWallet: {
    id: 'loading.screen.unrecoverableCardanoWalletMessage',
    defaultMessage:
      '!!!Unable to start Cardano wallet. Please submit a support request.',
    description:
      'Message on the loading screen when cardano-wallet kept crashing and is no longer restarted automatically.',
  },
  unrecoverable: {
    id: 'loading.screen.unrecoverableCardanoMessage',
    defaultMessage:
      '!!!Unable to start Cardano node. Please submit a support request.',
    description:
      'Message "Unable to start Cardano node. Please submit a support request." on the loading screen.',
  },
  connecting: {
    id: 'loading.screen.connectingToNetworkMessage',
    defaultMessage: '!!!Connecting to network',
    description: 'Message "Connecting to network" on the loading screen.',
  },
  reconnecting: {
    id: 'loading.screen.reconnectingToNetworkMessage',
    defaultMessage: '!!!Network connection lost - reconnecting',
    description:
      'Message "Network connection lost - reconnecting" on the loading screen.',
  },
  reconnectingDescription: {
    id: 'loading.screen.reconnectingToNetworkDescription',
    defaultMessage:
      '!!!Daedalus is trying to reconnect. Your wallets stay on this computer, and you do not need your recovery phrase.',
    description:
      'Text under the "Network connection lost - reconnecting" heading on the loading screen. It tells the user that their wallets stay on this computer and no recovery phrase is needed.',
  },
  loadingWalletData: {
    id: 'loading.screen.loadingWalletData',
    defaultMessage: '!!!Loading wallet data',
    description: 'Message "Loading wallet data" on the loading screen.',
  },
  loadingWalletDataDescription: {
    id: 'loading.screen.loadingWalletDataDescription',
    defaultMessage:
      '!!!Your wallets stay on this computer, and you do not need your recovery phrase.',
    description:
      'Text under the "Loading wallet data" heading on the loading screen. It tells the user that their wallets stay on this computer and no recovery phrase is needed.',
  },
  tlsCertificateNotValidError: {
    id: 'loading.screen.errors.tlsCertificateNotValidPleaseRestartError',
    defaultMessage: '!!!TLS certificate is not valid, please restart Daedalus.',
    description: 'The TLS cert is not valid and Daedalus should be restarted',
  },
  restartingWallet: {
    id: 'loading.screen.restartingCardanoWalletMessage',
    defaultMessage: '!!!Restarting Cardano wallet',
    description:
      "Message on the loading screen while cardano-wallet restarts at the user's request.",
  },
  stoppingWalletProgress: {
    id: 'loading.screen.stoppingCardanoWalletProgress',
    defaultMessage: '!!!Stopping Cardano wallet ({elapsed})',
    description:
      'Shutdown progress on the loading screen while cardano-wallet stops. {elapsed} is the time spent in this step, as minutes:seconds.',
  },
  stoppingNodeProgress: {
    id: 'loading.screen.stoppingCardanoNodeProgress',
    defaultMessage:
      '!!!Waiting for Cardano node to close its database ({elapsed})',
    description:
      'Shutdown progress on the loading screen while cardano-node stops. {elapsed} is the time spent in this step, as minutes:seconds.',
  },
});

// Formats a duration as minutes:seconds, for example 83000 ms as "1:23".
export const formatStopElapsed = (ms: number): string => {
  const totalSeconds = Math.max(0, Math.floor(ms / 1000));
  const minutes = Math.floor(totalSeconds / 60);
  const seconds = totalSeconds % 60;
  return `${minutes}:${seconds < 10 ? '0' : ''}${seconds}`;
};

interface Props {
  cardanoNodeState: CardanoNodeState | null | undefined;
  blockSyncProgress: Record<BlockSyncType, number>;
  hasLoadedCurrentLocale: boolean;
  hasBeenConnected: boolean;
  isTlsCertInvalid: boolean;
  isConnected: boolean;
  isNodeStopping: boolean;
  isNodeStopped: boolean;
  isVerifyingBlockchain: boolean;
  nodeStartupPhase?: string | null;
  backendStopProgress?: BackendStopProgress | null;
  isWalletUnrecoverable?: boolean;
  isRestartingWallet?: boolean;
}

export default class SyncingConnectingStatus extends Component<Props> {
  static contextTypes = {
    intl: intlShape.isRequired,
  };

  _getConnectingMessage = (): {
    connectingMessage: string;
    connectingDescription?: string;
  } => {
    const {
      cardanoNodeState,
      hasBeenConnected,
      isTlsCertInvalid,
      isConnected,
      isNodeStopping,
      isWalletUnrecoverable,
      isRestartingWallet,
    } = this.props;
    let connectingMessage;

    // Daedalus is quitting or restarting the backend on request: the wallet
    // may still answer for a moment, and its disconnection is part of the
    // stop, not a lost connection.
    if (isNodeStopping && isRestartingWallet) {
      return { connectingMessage: messages.restartingWallet };
    }
    if (isNodeStopping) {
      return {
        connectingMessage: messages.stopping,
        connectingDescription: messages.stoppingDescription,
      };
    }

    // The watchdog gave up restarting a process that kept crashing. STOPPED,
    // CRASHED and ERRORED share this state, so it is checked before them.
    if (cardanoNodeState === CardanoNodeStates.UNRECOVERABLE) {
      return {
        connectingMessage: isWalletUnrecoverable
          ? messages.unrecoverableWallet
          : messages.unrecoverable,
      };
    }

    if (isConnected) {
      return {
        connectingMessage: messages.loadingWalletData,
        connectingDescription: messages.loadingWalletDataDescription,
      };
    }

    let connectingDescription;

    switch (cardanoNodeState) {
      case null:
      case CardanoNodeStates.STARTING:
        connectingMessage = messages.starting;
        connectingDescription = messages.startingDescription;
        break;

      case CardanoNodeStates.STOPPING:
      case CardanoNodeStates.EXITING:
        connectingMessage = messages.stopping;
        connectingDescription = messages.stoppingDescription;
        break;

      case CardanoNodeStates.STOPPED:
        connectingMessage = messages.stopped;
        break;

      case CardanoNodeStates.UPDATING:
        connectingMessage = messages.updating;
        break;

      case CardanoNodeStates.UPDATED:
        connectingMessage = messages.updated;
        break;

      case CardanoNodeStates.CRASHED:
      case CardanoNodeStates.ERRORED:
        connectingMessage = messages.crashed;
        break;

      case CardanoNodeStates.UNRECOVERABLE:
        connectingMessage = messages.unrecoverable;
        break;

      case CardanoNodeStates.RUNNING:
      default:
        connectingMessage = hasBeenConnected
          ? messages.reconnecting
          : messages.connecting;
    }

    const isConnectingMessage =
      connectingMessage === messages.connecting ||
      connectingMessage === messages.reconnecting;

    if (isTlsCertInvalid && isConnectingMessage) {
      connectingMessage = messages.tlsCertificateNotValidError;
    } else if (connectingMessage === messages.reconnecting) {
      connectingDescription = messages.reconnectingDescription;
    }

    return {
      connectingMessage,
      connectingDescription,
    };
  };

  render() {
    const { intl } = this.context;
    const {
      isConnected,
      isNodeStopping,
      isNodeStopped,
      isTlsCertInvalid,
      isVerifyingBlockchain,
      hasLoadedCurrentLocale,
      blockSyncProgress,
      cardanoNodeState,
      nodeStartupPhase,
      backendStopProgress,
    } = this.props;
    if (!hasLoadedCurrentLocale) return null;

    const { connectingMessage, connectingDescription } =
      this._getConnectingMessage();

    if (
      (cardanoNodeState === CardanoNodeStates.RUNNING ||
        cardanoNodeState === CardanoNodeStates.STARTING) &&
      isVerifyingBlockchain
    ) {
      // The watchdog starts the wallet once the node reports its chain
      // database ready.
      const isStartingWallet = nodeStartupPhase === 'chainDbReady';
      return (
        <div className={classNames([styles.component, styles.connecting])}>
          <h1 className={styles.headline}>
            {intl.formatMessage(
              isStartingWallet ? messages.startingWallet : messages.starting
            )}
          </h1>
          <div
            className={classNames([styles.description, styles.progressIntro])}
          >
            <FormattedHTMLMessage
              {...(isStartingWallet
                ? messages.startingWalletDescription
                : messages.startingDescription)}
            />
          </div>
          <SyncingProgress {...blockSyncProgress} />
        </div>
      );
    }

    const showEllipsis =
      !isConnected && (isNodeStopped || (isTlsCertInvalid && !isNodeStopping));
    const componentStyles = classNames([
      styles.component,
      isConnected ? styles.syncing : styles.connecting,
    ]);
    const headlineStyles = classNames([
      styles.headline,
      showEllipsis ? styles.withoutAnimation : null,
    ]);

    const startupPhaseLabel =
      cardanoNodeState === CardanoNodeStates.STARTING && nodeStartupPhase
        ? (NODE_STARTUP_PHASE_LABELS[nodeStartupPhase as NodeStartupPhase] ??
          nodeStartupPhase)
        : null;

    const stopProgressMessage =
      backendStopProgress?.stage === 'stopping_wallet'
        ? messages.stoppingWalletProgress
        : messages.stoppingNodeProgress;
    const stopProgressLabel =
      isNodeStopping && backendStopProgress
        ? intl.formatMessage(stopProgressMessage, {
            elapsed: formatStopElapsed(backendStopProgress.elapsedMs),
          })
        : null;

    return (
      <div className={componentStyles}>
        <h1 className={headlineStyles}>
          {intl.formatMessage(connectingMessage)}
        </h1>
        <div className={styles.description}>
          {startupPhaseLabel ? (
            <span>{startupPhaseLabel}</span>
          ) : (
            connectingDescription && (
              // @ts-ignore
              <FormattedHTMLMessage {...connectingDescription} />
            )
          )}
        </div>
        {stopProgressLabel && (
          <div className={styles.description}>{stopProgressLabel}</div>
        )}
      </div>
    );
  }
}
