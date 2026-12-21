import { BrowserWindow } from 'electron';
import compressLogsApi from './compress-logs';
import { getCachedBackendStatusChannel } from './backendStatusChannel';
import { getWalletConnectionChannel } from './walletConnectionChannel';
import { mithrilCommandChannel } from './mithrilCommandChannel';
import { handleChainStorageRequests } from './chainStorageChannel';
import { backendLifecycle } from '../BackendLifecycle';
import downloadLogsApi from './download-logs';
import { handleElectronStoreChannel } from './electronStoreConversation';
import getLogsApi from './get-logs';
import loadAsset from './load-asset';
import getGpuStatus from './get-gpu-status';
import { downloadManagerChannel } from './downloadManagerChannel';
import getRecoveryWalletIdChannel from './getRecoveryWalletIdChannel';
import { handleHardwareWalletRequests } from './getHardwareWalletChannel';
import { handleBugReportRequests } from './bugReportRequestChannel';
import { handleFileMetaRequests } from './generateFileMetaChannel';
import { handlePaperWalletRequests } from './generatePaperWalletChannel';
import { handleAddressPDFRequests } from './generateAddressPDFChannel';
import { handleVotingPDFRequests } from './generateVotingPDFChannel';
import { saveQRCodeImageRequests } from './saveQRCodeImageChannel';
import { handleRewardsCsvRequests } from './generateCsvChannel';
import { handleFileDialogRequests } from './show-file-dialog-channels';
import { handleAddressIntrospectionRequests } from './introspect-address';
import { handleManageAppUpdateRequests } from './manageAppUpdateChannel';
import { MainIpcChannel } from './lib/MainIpcChannel';
import { createChannels } from './createHardwareWalletIPCChannels';
import { handleGovernanceAnchorRequests } from './governanceAnchorChannel';
import { handleExportWalletsRequests } from './exportWalletsChannel';
import { handleWindowControlRequests } from './windowControlChannels';
import { currentWindowSender } from './lib/currentWindowSender';
import { handleDappBrowserRequests } from './dappBrowser';
import { handleWalletApprovalRequests } from './walletApproval';
import { handleCip30BrokerRequests } from '../cip30/Cip30Broker';
import { handleDappConnectionRequests } from './dappConnections';
import { handleDappCollateralRequests } from './collateral';
import { handleNativeTransactionApprovalRequests } from './nativeTransactionApproval';
import { handleNodeMetricsRequests } from './nodeMetricsChannel';
import { isDojo } from '../config';

const hardwareWalletChannels = createChannels(MainIpcChannel);

export default (window: BrowserWindow) => {
  currentWindowSender.bind(window);
  compressLogsApi();
  downloadLogsApi();
  getLogsApi();
  handleWindowControlRequests(window);
  loadAsset();
  getGpuStatus();
  handleBugReportRequests();
  handleFileMetaRequests();
  handlePaperWalletRequests();
  handleAddressPDFRequests();
  handleVotingPDFRequests();
  saveQRCodeImageRequests();
  handleRewardsCsvRequests();
  handleFileDialogRequests(window);
  handleAddressIntrospectionRequests();
  handleManageAppUpdateRequests(window);
  handleGovernanceAnchorRequests();
  handleExportWalletsRequests();
  downloadManagerChannel(window);
  getRecoveryWalletIdChannel();
  handleElectronStoreChannel();
  handleDappBrowserRequests(window);
  handleWalletApprovalRequests(window);
  handleCip30BrokerRequests();
  handleDappConnectionRequests();
  handleDappCollateralRequests();
  handleNativeTransactionApprovalRequests();
  handleHardwareWalletRequests(window, hardwareWalletChannels);
  // The network pulse exists in a Dojo build alone.
  if (isDojo) handleNodeMetricsRequests();

  // Watchdog IPC
  handleChainStorageRequests();
  getCachedBackendStatusChannel.onRequest(() =>
    Promise.resolve(
      backendLifecycle.getState() ?? {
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
        defaultChainPath: null,
        customChainPath: null,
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
      }
    )
  );
  getWalletConnectionChannel.onRequest(() =>
    Promise.resolve(backendLifecycle.getWalletConnection())
  );
  mithrilCommandChannel.onReceive((cmd) => {
    backendLifecycle.sendMithrilCommand(cmd);
    return Promise.resolve();
  });
};
