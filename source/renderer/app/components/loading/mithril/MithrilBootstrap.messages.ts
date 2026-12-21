import { defineMessages } from 'react-intl';
import type { ReactIntlMessage } from '../../../types/i18nTypes';

const messages: Record<string, ReactIntlMessage> = defineMessages({
  title: {
    id: 'loading.mithrilBootstrap.title',
    defaultMessage: '!!!Fast sync with Mithril',
    description: 'Headline for the Mithril bootstrap prompt.',
  },
  progressSubtitle: {
    id: 'loading.mithrilBootstrap.progress.subtitle',
    defaultMessage:
      '!!!Snapshot download and verification time can vary based on your network connection and storage performance.',
    description: 'Supporting copy shown under the Mithril progress view title.',
  },
  description: {
    id: 'loading.mithrilBootstrap.description',
    defaultMessage:
      '!!!Mithril can download a verified snapshot to sync your blockchain data faster. Choose a snapshot and continue, or do a Blockchain Sync from Genesis.',
    description: 'Description for the Mithril bootstrap prompt.',
  },
  accept: {
    id: 'loading.mithrilBootstrap.accept',
    defaultMessage: '!!!Use Mithril fast sync',
    description: 'Button label to accept Mithril bootstrap.',
  },
  decline: {
    id: 'loading.mithrilBootstrap.decline',
    defaultMessage: '!!!Blockchain Sync from Genesis',
    description: 'Button label to decline Mithril bootstrap.',
  },
  genesisOnlyTitle: {
    id: 'loading.mithrilBootstrap.genesisOnlyTitle',
    defaultMessage: '!!!Sync the blockchain',
    description:
      'Headline for the blockchain sync prompt of a network without Mithril fast sync.',
  },
  genesisOnlyDescription: {
    id: 'loading.mithrilBootstrap.genesisOnlyDescription',
    defaultMessage:
      '!!!Mithril fast sync is not available on this network. Daedalus syncs the blockchain from genesis.',
    description:
      'Description for the blockchain sync prompt of a network without Mithril fast sync.',
  },
  selectLabel: {
    id: 'loading.mithrilBootstrap.selectLabel',
    defaultMessage: '!!!Snapshot',
    description: 'Label for the snapshot selector.',
  },
  snapshotLatest: {
    id: 'loading.mithrilBootstrap.snapshotLatest',
    defaultMessage: '!!!Latest snapshot',
    description: 'Label for the latest snapshot option.',
  },
  snapshotDetailsTitle: {
    id: 'loading.mithrilBootstrap.snapshotDetailsTitle',
    defaultMessage: '!!!Snapshot details',
    description: 'Title for the snapshot metadata section.',
  },
  snapshotDetailsUnavailable: {
    id: 'loading.mithrilBootstrap.snapshotDetailsUnavailable',
    defaultMessage: '!!!Snapshot details unavailable',
    description: 'Fallback text when snapshot metadata is missing.',
  },
  snapshotSizeLabel: {
    id: 'loading.mithrilBootstrap.snapshotSizeLabel',
    defaultMessage: '!!!Size',
    description: 'Label for snapshot size metadata.',
  },
  snapshotCreatedLabel: {
    id: 'loading.mithrilBootstrap.snapshotCreatedLabel',
    defaultMessage: '!!!Created',
    description: 'Label for snapshot creation date metadata.',
  },
  snapshotNodeVersionLabel: {
    id: 'loading.mithrilBootstrap.snapshotNodeVersionLabel',
    defaultMessage: '!!!Node version',
    description: 'Label for snapshot node version metadata.',
  },
  snapshotDigestLabel: {
    id: 'loading.mithrilBootstrap.snapshotDigestLabel',
    defaultMessage: '!!!Digest',
    description: 'Label for snapshot digest metadata.',
  },
  progressElapsedLabel: {
    id: 'loading.mithrilBootstrap.progress.elapsedLabel',
    defaultMessage: '!!!Elapsed time:',
    description: 'Label for Mithril elapsed time metadata.',
  },
  cancel: {
    id: 'loading.mithrilBootstrap.cancel',
    defaultMessage: '!!!Cancel',
    description: 'Button label to cancel Mithril bootstrap.',
  },
  errorTitle: {
    id: 'loading.mithrilBootstrap.errorTitle',
    defaultMessage: '!!!Mithril bootstrap failed',
    description: 'Generic title for the Mithril bootstrap error state.',
  },
  errorRebuildTitle: {
    id: 'loading.mithrilBootstrap.error.rebuild.title',
    defaultMessage: '!!!Could not rebuild the blockchain data',
    description:
      'Title of the Mithril error view when a rebuild of the blockchain data failed or was refused.',
  },
  startFailureHint: {
    id: 'loading.mithrilBootstrap.startFailureHint',
    defaultMessage:
      '!!!The node could not start with the restored chain data. Wipe the chain and try Mithril Sync again, or do a Blockchain Sync from Genesis.',
    description: 'Hint for node-start failures after Mithril bootstrap.',
  },
  errorRetry: {
    id: 'loading.mithrilBootstrap.error.retry',
    defaultMessage: '!!!Retry',
    description:
      'Button label on the Mithril error view that runs Mithril Sync again.',
  },
  errorReplayLedger: {
    id: 'loading.mithrilBootstrap.error.replayLedger',
    defaultMessage: '!!!Keep blocks and replay ledger',
    description:
      'Button label on the Mithril error view that keeps verified downloaded blocks and replays the ledger after conversion fails.',
  },
  errorReplayLedgerHint: {
    id: 'loading.mithrilBootstrap.error.replayLedgerHint',
    defaultMessage:
      '!!!Keep the verified downloaded blocks and replay the ledger on this computer without downloading the blocks again. This can take several hours on mainnet. For a partial sync, replay continues from the existing local ledger snapshot when possible.',
    description:
      'Explain the local ledger replay option after conversion failure.',
  },
  errorReplayPreparationTitle: {
    id: 'loading.mithrilBootstrap.error.replayPreparation.title',
    defaultMessage: '!!!Could not prepare ledger replay',
    description:
      'Title on the Mithril error view when verified downloaded data could not be prepared for local ledger replay.',
  },
  errorReplayPreparationHint: {
    id: 'loading.mithrilBootstrap.error.replayPreparation.hint',
    defaultMessage:
      '!!!Daedalus could not prepare the downloaded data for ledger replay. Retry Mithril Sync, or continue with blockchain sync.',
    description:
      'Recovery guidance when preparation for local ledger replay fails.',
  },
  errorSkip: {
    id: 'loading.mithrilBootstrap.error.skip',
    defaultMessage: '!!!Skip to blockchain sync',
    description:
      'Button label on the Mithril error view that starts a Blockchain Sync from Genesis instead of Mithril.',
  },
  errorNotNow: {
    id: 'loading.mithrilBootstrap.error.notNow',
    defaultMessage: '!!!Not now',
    description:
      'Button label on the Mithril error view after a rebuild was refused before it deleted anything, for example because the Mithril service could not be reached or the drive has too little free space. Cardano node has already started again on the existing blockchain data; the button closes the error view and continues with that data.',
  },
  errorChainRemovedHint: {
    id: 'loading.mithrilBootstrap.error.chainRemovedHint',
    defaultMessage:
      '!!!The old blockchain data was removed. Retry downloads it again with Mithril, or choose how to sync.',
    description:
      'Note on the Mithril error view when a rebuild failed after it had already removed the old blockchain data.',
  },
  errorChainRemovedRetryHint: {
    id: 'loading.mithrilBootstrap.error.chainRemovedRetryHint',
    defaultMessage:
      '!!!The old blockchain data was removed. Retry downloads it again with Mithril.',
    description:
      'Note on the Mithril error view when the install of a rebuild failed after the old blockchain data was removed, where Retry is the only action.',
  },
  errorInstallUnfinishedHint: {
    id: 'loading.mithrilBootstrap.error.installUnfinishedHint',
    defaultMessage:
      '!!!A download of the blockchain data did not finish installing. Retry downloads it again with Mithril, or choose how to sync.',
    description:
      'Note on the Mithril error view when a Mithril install began changing the blockchain data and did not finish, for example because Daedalus was closed during the first download, without any old blockchain data having been removed.',
  },
  errorInstallUnfinishedRetryHint: {
    id: 'loading.mithrilBootstrap.error.installUnfinishedRetryHint',
    defaultMessage:
      '!!!A download of the blockchain data did not finish installing. Retry downloads it again with Mithril.',
    description:
      'Note on the Mithril error view when a Mithril install that was not a rebuild failed part-way, where Retry is the only action.',
  },
  errorChooseLocation: {
    id: 'loading.mithrilBootstrap.error.chooseLocation',
    defaultMessage: '!!!Choose another location',
    description:
      'Button label on the Mithril error view that opens the blockchain data location picker, shown when the drive is too full or the folder holds other files.',
  },
  errorChooseSync: {
    id: 'loading.mithrilBootstrap.error.chooseSync',
    defaultMessage: '!!!Choose how to sync',
    description:
      'Button label on the Mithril error view that opens the choice between Mithril fast sync and a Blockchain Sync from Genesis, after the old blockchain data was removed.',
  },
  decisionChainRemovedNotice: {
    id: 'loading.mithrilBootstrap.decisionChainRemovedNotice',
    defaultMessage:
      '!!!The old blockchain data was removed, so the blockchain needs to be synced again.',
    description:
      'Note on the Mithril bootstrap prompt when a rebuild removed the old blockchain data and did not finish.',
  },
  decisionInstallUnfinishedNotice: {
    id: 'loading.mithrilBootstrap.decisionInstallUnfinishedNotice',
    defaultMessage:
      '!!!A download of the blockchain data did not finish installing, so the blockchain needs to be synced again.',
    description:
      'Note on the Mithril bootstrap prompt when a Mithril install began changing the blockchain data and did not finish, without any old blockchain data having been removed.',
  },
  errorInsufficientSpaceHint: {
    id: 'loading.mithrilBootstrap.error.insufficientSpaceHint',
    defaultMessage:
      '!!!There is not enough free space on the drive that holds the blockchain data. Your blockchain data has not been changed. Free some space on that drive and retry, or choose another location.',
    description:
      'Hint for the INSUFFICIENT_SPACE error on the Mithril error view, shown when a rebuild was refused before it deleted anything because the drive that holds the blockchain data is too full for the download.',
  },
  errorInsufficientSpaceRemovedHint: {
    id: 'loading.mithrilBootstrap.error.insufficientSpace.removedHint',
    defaultMessage:
      '!!!There is not enough free space on the drive that holds the blockchain data. Free some space on that drive and retry, or choose another location.',
    description:
      'Hint for the INSUFFICIENT_SPACE error on the Mithril error view after an earlier rebuild attempt removed the old blockchain data, so it does not say the data is unchanged.',
  },
  errorRebuildMarkerFailedHint: {
    id: 'loading.mithrilBootstrap.error.rebuildMarkerFailed.hint',
    defaultMessage:
      '!!!Daedalus could not record the rebuild in its data folder, so it changed nothing. Check that the data folder is writable and retry.',
    description:
      'Hint for the REBUILD_MARKER_FAILED error on the Mithril error view, shown when a rebuild was refused before it deleted anything because Daedalus could not write the record of the rebuild to its data folder.',
  },
  errorRebuildMarkerFailedRemovedHint: {
    id: 'loading.mithrilBootstrap.error.rebuildMarkerFailed.removedHint',
    defaultMessage:
      '!!!Daedalus could not record the rebuild in its data folder. Check that the data folder is writable and retry.',
    description:
      'Hint for the REBUILD_MARKER_FAILED error on the Mithril error view after an earlier rebuild attempt removed the old blockchain data, so it does not say nothing was changed.',
  },
  errorMarkerFailedHint: {
    id: 'loading.mithrilBootstrap.error.markerFailed.hint',
    defaultMessage:
      '!!!Daedalus could not write to its data folder before installing the downloaded blockchain data, so it did not install it. Check that the data folder is writable and retry.',
    description:
      'Hint for the MARKER_FAILED error on the Mithril error view, shown when Daedalus could not write to its data folder after the download and before the install, so the downloaded blockchain data was not installed.',
  },
  errorProbeFailedHint: {
    id: 'loading.mithrilBootstrap.error.probeFailed.hint',
    defaultMessage:
      '!!!Daedalus could not reach the Mithril service. Your blockchain data has not been changed. Check your internet connection and try again.',
    description:
      'Hint shown when the Mithril service could not be reached before anything was changed or deleted.',
  },
  errorProbeFailedRemovedHint: {
    id: 'loading.mithrilBootstrap.error.probeFailed.removedHint',
    defaultMessage:
      '!!!Daedalus could not reach the Mithril service. Check your internet connection and try again.',
    description:
      'Hint shown when the Mithril service could not be reached after an earlier rebuild attempt removed the old blockchain data, so it does not say the data is unchanged.',
  },
  errorInvalidChainPathHint: {
    id: 'loading.mithrilBootstrap.error.invalidChainPath.hint',
    defaultMessage:
      '!!!Daedalus cannot rebuild the blockchain data in this folder. Choose a different blockchain data location and try again.',
    description:
      'Hint shown when the configured blockchain data location cannot be used for a rebuild.',
  },
  errorChainDirNotReplaceableHint: {
    id: 'loading.mithrilBootstrap.error.chainDirNotReplaceable.hint',
    defaultMessage:
      '!!!The blockchain data folder contains other files, so Daedalus did not delete it. Move those files elsewhere and retry, or choose another location.',
    description:
      'Hint shown when the blockchain data folder holds files that are not blockchain data, so a rebuild refused to delete it.',
  },
  errorChainDirNotReplaceableRemovedHint: {
    id: 'loading.mithrilBootstrap.error.chainDirNotReplaceable.removedHint',
    defaultMessage:
      '!!!The blockchain data folder contains other files, so Daedalus cannot install the blockchain data there. Move those files elsewhere and retry, or choose another location.',
    description:
      'Hint shown when the blockchain data folder holds files that are not blockchain data, after an earlier rebuild attempt removed the old blockchain data.',
  },
  errorChainDirOtherNetworkHint: {
    id: 'loading.mithrilBootstrap.error.chainDirOtherNetwork.hint',
    defaultMessage:
      '!!!The blockchain data folder holds data for a different Cardano network, so Daedalus did not change it. Choose a different blockchain data location and try again.',
    description:
      'Hint shown when the blockchain data folder holds another Cardano network, so a rebuild refused to change it.',
  },
  errorChainDirOtherNetworkRemovedHint: {
    id: 'loading.mithrilBootstrap.error.chainDirOtherNetwork.removedHint',
    defaultMessage:
      '!!!The blockchain data folder holds data for a different Cardano network. Choose a different blockchain data location and try again.',
    description:
      'Hint shown when the blockchain data folder holds another Cardano network, after an earlier rebuild attempt removed the old blockchain data.',
  },
  errorWipeFailedHint: {
    id: 'loading.mithrilBootstrap.error.wipeFailed.hint',
    defaultMessage:
      '!!!Daedalus could not delete the blockchain data files. Close any other programs that might be using the blockchain folder, then retry.',
    description:
      'Hint shown when deleting the old blockchain data failed during a rebuild, typically because another program holds a file open.',
  },
  stepPreparing: {
    id: 'loading.mithrilBootstrap.step.preparing',
    defaultMessage: '!!!Preparing',
    description: 'Label for the preparing step in the Mithril step indicator.',
  },
  stepDownloading: {
    id: 'loading.mithrilBootstrap.step.downloading',
    defaultMessage: '!!!Downloading',
    description:
      'Label for the downloading step in the Mithril step indicator.',
  },
  stepFinalizing: {
    id: 'loading.mithrilBootstrap.step.finalizing',
    defaultMessage: '!!!Finalizing',
    description: 'Label for the finalizing step in the Mithril step indicator.',
  },
  stepIndicatorLabel: {
    id: 'loading.mithrilBootstrap.stepIndicatorLabel',
    defaultMessage: '!!!Mithril Sync progress',
    description: 'Accessible label for the Mithril step indicator list.',
  },
  stepIndicatorDetailsLabel: {
    id: 'loading.mithrilBootstrap.stepIndicatorDetailsLabel',
    defaultMessage: '!!!{stepName} details',
    description:
      'Accessible label for nested Mithril step indicator details lists.',
  },
  snapshotSelectorGroupLabel: {
    id: 'loading.mithrilBootstrap.snapshotSelectorGroupLabel',
    defaultMessage: '!!!Snapshot selection',
    description: 'Accessible label for the Mithril snapshot selector group.',
  },
  errorDownloadTitle: {
    id: 'loading.mithrilBootstrap.error.download.title',
    defaultMessage: '!!!Snapshot download failed',
    description: 'Title for Mithril download-stage failures.',
  },
  errorDownloadHint: {
    id: 'loading.mithrilBootstrap.error.download.hint',
    defaultMessage:
      '!!!Check your network connection and try the download again.',
    description: 'Hint shown for Mithril download-stage failures.',
  },
  errorVerifyTitle: {
    id: 'loading.mithrilBootstrap.error.verify.title',
    defaultMessage: '!!!Snapshot verification failed',
    description: 'Title for Mithril verification-stage failures.',
  },
  errorVerifyHint: {
    id: 'loading.mithrilBootstrap.error.verify.hint',
    defaultMessage:
      '!!!Daedalus could not verify the snapshot integrity. Try another snapshot or do a Blockchain Sync from Genesis.',
    description: 'Hint shown for Mithril verification-stage failures.',
  },
  errorConvertTitle: {
    id: 'loading.mithrilBootstrap.error.convert.title',
    defaultMessage: '!!!Ledger conversion failed',
    description: 'Title for Mithril conversion-stage failures.',
  },
  errorConvertHint: {
    id: 'loading.mithrilBootstrap.error.convert.hint',
    defaultMessage:
      '!!!Daedalus could not prepare the downloaded snapshot for use. Try again or do a Blockchain Sync from Genesis.',
    description: 'Hint shown for Mithril conversion-stage failures.',
  },
  errorNodeStartTitle: {
    id: 'loading.mithrilBootstrap.error.nodeStart.title',
    defaultMessage: '!!!Node failed to start',
    description: 'Title for node-start failures after Mithril bootstrap.',
  },
  errorDetailsHeader: {
    id: 'loading.mithrilBootstrap.errorDetailsHeader',
    defaultMessage: '!!!Technical details',
    description:
      'Collapsed technical-details section header on the Mithril error view (bootstrap and Mithril Sync overlays).',
  },
  progressDiskCheck: {
    id: 'loading.mithrilBootstrap.progress.diskCheck',
    defaultMessage: '!!!Checking local disk info',
    description:
      'Label for Mithril progress step 1 (mithril-client disk-check step).',
  },
  progressCertificateChain: {
    id: 'loading.mithrilBootstrap.progress.certificateChain',
    defaultMessage: '!!!Fetching certificate chain',
    description:
      'Label for Mithril progress step 2 (mithril-client certificate-chain step).',
  },
  progressDownloadingSnapshot: {
    id: 'loading.mithrilBootstrap.progress.downloadingSnapshot',
    defaultMessage: '!!!Downloading snapshot data',
    description:
      'Label for Mithril progress step 3 (mithril-client downloading-snapshot step).',
  },
  progressVerifyingDigests: {
    id: 'loading.mithrilBootstrap.progress.verifyingDigests',
    defaultMessage: '!!!Verifying snapshot digests',
    description:
      'Label for Mithril progress step 4 (mithril-client verifying-digests step).',
  },
  progressVerifyingDatabase: {
    id: 'loading.mithrilBootstrap.progress.verifyingDatabase',
    defaultMessage: '!!!Verifying database integrity',
    description:
      'Label for Mithril progress step 5 (mithril-client verifying-database step).',
  },
  progressComputingMessage: {
    id: 'loading.mithrilBootstrap.progress.computingMessage',
    defaultMessage: '!!!Computing verification message',
    description:
      'Label for Mithril progress step 6 (mithril-client computing-message step).',
  },
  progressVerifyingSignature: {
    id: 'loading.mithrilBootstrap.progress.verifyingSignature',
    defaultMessage: '!!!Verifying snapshot signature',
    description:
      'Label for Mithril progress step 7 (mithril-client verifying-signature step).',
  },
  progressInstallSnapshot: {
    id: 'loading.mithrilBootstrap.progress.installSnapshot',
    defaultMessage: '!!!Moving snapshot to storage',
    description:
      'Label for Mithril progress install-snapshot finalizing step (moving/restoring snapshot to blockchain storage).',
  },
  progressMoveCaution: {
    id: 'loading.mithrilBootstrap.progress.moveCaution',
    defaultMessage:
      "!!!To preserve data integrity, please don't close Daedalus until this step is complete.",
    description:
      'Caution shown while the snapshot is being moved to blockchain storage (install-snapshot step), on both the bootstrap and Mithril Sync overlays.',
  },
  progressCleanup: {
    id: 'loading.mithrilBootstrap.progress.cleanup',
    defaultMessage: '!!!Cleaning up bootstrap files',
    description:
      'Label for Mithril progress cleanup finalizing step (removing bootstrap temporary files).',
  },
  progressConversion: {
    id: 'loading.mithrilBootstrap.progress.conversion',
    defaultMessage: '!!!Converting snapshot format',
    description:
      'Label for Mithril progress conversion finalizing step (only shown if format conversion is needed). Conversion-phase label only.',
  },
  progressCombinedLabel: {
    id: 'loading.mithrilBootstrap.progress.combinedLabel',
    defaultMessage: '!!!Snapshot Files and Ledger State',
    description:
      'Label for the combined Mithril download progress bar that merges snapshot files and ledger state progress (bootstrap flow).',
  },
  progressCombinedDetail: {
    id: 'loading.mithrilBootstrap.progress.combinedDetail',
    defaultMessage:
      '!!!Snapshot files: {snapshotDownloaded} / {snapshotTotal} files | Ledger state: {fastSyncDownloaded} / {fastSyncTotal}',
    description:
      'Detail line for the combined Mithril download progress bar showing snapshot and ledger state transfer totals (bootstrap flow).',
  },
  progressSnapshotFilesLabel: {
    id: 'loading.mithrilBootstrap.progress.snapshotFilesLabel',
    defaultMessage: '!!!Snapshot Files',
    description:
      'Label for the snapshot-files progress bar shown during the partial-sync downloading phase.',
  },
  progressSnapshotFilesDetail: {
    id: 'loading.mithrilBootstrap.progress.snapshotFilesDetail',
    defaultMessage: '!!!{filesDownloaded} / {filesTotal} files',
    description:
      'Detail line for the snapshot-files progress bar showing files downloaded vs total.',
  },
  progressLedgerStateLabel: {
    id: 'loading.mithrilBootstrap.progress.ledgerStateLabel',
    defaultMessage: '!!!Ledger State',
    description:
      'Label for the ledger-state progress bar shown during the partial-sync verification phase.',
  },
  progressSnapshotSizeContext: {
    id: 'loading.mithrilBootstrap.progress.snapshotSizeContext',
    defaultMessage: '!!!≈ {totalSize} total',
    description:
      'Static, real-size context appended to the Mithril download readout (derived from snapshot.size); not a moving bar.',
  },
  progressWaitingForNetwork: {
    id: 'loading.mithrilBootstrap.progress.waitingForNetwork',
    defaultMessage: '!!!Downloading will continue when the network returns.',
    description:
      'Line on the Mithril progress view while the download has stalled and the Mithril aggregator cannot be reached; the download continues by itself once the network is back.',
  },
  progressLongPhaseReassurance: {
    id: 'loading.mithrilBootstrap.progress.longPhaseReassurance',
    defaultMessage:
      '!!!This can take several minutes — Daedalus is still working.',
    description:
      'Reassurance line shown during long non-download Mithril phases (verifying/unpacking/converting/installing/finalizing) so the dialogue never looks frozen.',
  },
  nodeStoppingTitle: {
    id: 'loading.mithrilBootstrap.progress.nodeStoppingTitle',
    defaultMessage: '!!!Stopping Cardano node...',
    description:
      'Title shown for the in-dialogue node-stop frame (default; bootstrap fallback).',
  },
  nodeStoppingDetail: {
    id: 'loading.mithrilBootstrap.progress.nodeStoppingDetail',
    defaultMessage:
      '!!!Daedalus is stopping the Cardano node so it can restore verified chain data. This can take a couple of minutes.',
    description:
      'Detail copy shown for the in-dialogue node-stop frame (default; bootstrap fallback).',
  },
  nodeStartingTitle: {
    id: 'loading.mithrilBootstrap.progress.nodeStartingTitle',
    defaultMessage: '!!!Starting Cardano node...',
    description:
      'Title shown for the dedicated starting-node handoff state after Mithril snapshot restore.',
  },
  nodeStartingDetail: {
    id: 'loading.mithrilBootstrap.progress.nodeStartingDetail',
    defaultMessage:
      '!!!The Mithril snapshot has been restored. Cardano node is starting so Daedalus can continue syncing.',
    description:
      'Detail copy shown for the dedicated starting-node handoff state after Mithril restore.',
  },
  partialSyncTitle: {
    id: 'loading.mithrilPartialSync.title',
    defaultMessage: '!!!Mithril Sync',
    description:
      'Headline for the diagnostics-launched Mithril partial sync overlay.',
  },
  partialSyncProgressSubtitle: {
    id: 'loading.mithrilPartialSync.progress.subtitle',
    defaultMessage:
      '!!!Daedalus is restoring verified Mithril chain data. Download and verification time can vary based on your network connection and storage performance.',
    description:
      'Supporting copy shown under the Mithril partial sync progress title.',
  },
  partialSyncNodeStartingTitle: {
    id: 'loading.mithrilPartialSync.progress.nodeStartingTitle',
    defaultMessage: '!!!Starting Cardano node...',
    description:
      'Title shown while Cardano node starts after Mithril partial sync.',
  },
  partialSyncNodeStartingDetail: {
    id: 'loading.mithrilPartialSync.progress.nodeStartingDetail',
    defaultMessage:
      '!!!Mithril Sync has finished restoring chain data. Cardano node is starting so Daedalus can resume Blockchain Sync.',
    description:
      'Detail copy shown while Cardano node starts after Mithril partial sync.',
  },
  partialSyncNodeStoppingTitle: {
    id: 'loading.mithrilPartialSync.progress.nodeStoppingTitle',
    defaultMessage: '!!!Stopping Cardano node...',
    description:
      'Title shown while the Cardano node is being stopped before Mithril partial sync restores chain data.',
  },
  partialSyncNodeStoppingDetail: {
    id: 'loading.mithrilPartialSync.progress.nodeStoppingDetail',
    defaultMessage:
      '!!!Daedalus is stopping the Cardano node before restoring verified Mithril chain data. This can take a couple of minutes.',
    description:
      'Detail copy shown while the Cardano node is being stopped before Mithril partial sync restores chain data.',
  },
  partialSyncCancellingTitle: {
    id: 'loading.mithrilPartialSync.progress.cancellingTitle',
    defaultMessage: '!!!Cleaning up...',
    description:
      'Title shown while Daedalus is cleaning up after a cancelled Mithril partial sync.',
  },
  partialSyncCancellingDetail: {
    id: 'loading.mithrilPartialSync.progress.cancellingDetail',
    defaultMessage:
      '!!!Daedalus is cleaning up Mithril Sync before you continue.',
    description:
      'Detail copy shown while Daedalus is cleaning up after a cancelled Mithril partial sync.',
  },
  partialSyncCompletedSubtitle: {
    id: 'loading.mithrilPartialSync.completed.subtitle',
    defaultMessage: '!!!Mithril Sync completed successfully.',
    description:
      'Supporting copy shown after Mithril partial sync reaches completed status.',
  },
  partialSyncCompletedTransition: {
    id: 'loading.mithrilPartialSync.completed.transition',
    defaultMessage: '!!!Returning to Daedalus...',
    description:
      'Spinner caption shown on the completed Mithril partial sync overlay while it auto-hands-off back to the normal Daedalus loading flow.',
  },
  partialSyncFailedTitle: {
    id: 'loading.mithrilPartialSync.error.failed.title',
    defaultMessage: '!!!Mithril Sync failed',
    description: 'Title for Mithril partial sync failed terminal state.',
  },
  partialSyncFailedHint: {
    id: 'loading.mithrilPartialSync.error.failed.hint',
    defaultMessage:
      '!!!Use one of the available recovery actions to retry Mithril Sync, restart normally, or wipe chain data and do a full Mithril Sync.',
    description: 'Hint shown for Mithril partial sync failed terminal state.',
  },
  partialSyncFinalizeFailedTitle: {
    id: 'loading.mithrilPartialSync.error.finalizeFailed.title',
    defaultMessage: '!!!Finishing Mithril Sync failed',
    description:
      'Title shown when the automatic finalize hand-off after a completed Mithril partial sync fails twice.',
  },
  partialSyncFinalizeFailedHint: {
    id: 'loading.mithrilPartialSync.error.finalizeFailed.hint',
    defaultMessage:
      '!!!Mithril Sync completed, but Daedalus could not finish the final cleanup step. Try again to continue to Daedalus.',
    description:
      'Hint shown when the automatic finalize hand-off after a completed Mithril partial sync fails twice.',
  },
  partialSyncFinalizeFailedRetry: {
    id: 'loading.mithrilPartialSync.error.finalizeFailed.retry',
    defaultMessage: '!!!Try again',
    description:
      'Retry action label on the finalize-failed error view; re-invokes the finalize hand-off.',
  },
  partialSyncCancelledTitle: {
    id: 'loading.mithrilPartialSync.error.cancelled.title',
    defaultMessage: '!!!Mithril Sync was cancelled',
    description: 'Title for Mithril partial sync cancelled terminal state.',
  },
  partialSyncCancelledHint: {
    id: 'loading.mithrilPartialSync.error.cancelled.hint',
    defaultMessage:
      '!!!Mithril Sync was stopped before it finished. Your existing chain data is unchanged — choose how to continue below.',
    description:
      'Calmer hint shown when the user cancelled Mithril partial sync (distinct from the failed hint).',
  },
  partialSyncErrorLatestDriftTitle: {
    id: 'loading.mithrilPartialSync.error.latestDrift.title',
    defaultMessage: '!!!The verified Mithril snapshot moved on',
    description:
      'Title shown when PARTIAL_SYNC_LATEST_DRIFT is emitted (a newer verified snapshot appeared while preparing).',
  },
  partialSyncErrorLatestDriftHint: {
    id: 'loading.mithrilPartialSync.error.latestDrift.hint',
    defaultMessage:
      '!!!A newer verified snapshot became available while Daedalus was preparing. Retry Mithril Sync to use the refreshed snapshot — your chain data was not changed.',
    description:
      'Retriable hint shown for PARTIAL_SYNC_LATEST_DRIFT (pre-cutover; not a silent reset).',
  },
  partialSyncErrorStagedDbInvalidTitle: {
    id: 'loading.mithrilPartialSync.error.stagedDbInvalid.title',
    defaultMessage: '!!!The Mithril snapshot could not be verified',
    description:
      'Title shown when PARTIAL_SYNC_STAGED_DB_INVALID is emitted (staged output incomplete or invalid).',
  },
  partialSyncErrorStagedDbInvalidHint: {
    id: 'loading.mithrilPartialSync.error.stagedDbInvalid.hint',
    defaultMessage:
      '!!!The downloaded snapshot was incomplete or did not match the expected verified chain data. Choose how to continue below.',
    description: 'Hint shown for PARTIAL_SYNC_STAGED_DB_INVALID.',
  },
  partialSyncErrorDownloadFailedTitle: {
    id: 'loading.mithrilPartialSync.error.downloadFailed.title',
    defaultMessage: '!!!Downloading the Mithril snapshot failed',
    description:
      'Title shown when PARTIAL_SYNC_DOWNLOAD_COMMAND_FAILED is emitted.',
  },
  partialSyncErrorDownloadFailedHint: {
    id: 'loading.mithrilPartialSync.error.downloadFailed.hint',
    defaultMessage:
      '!!!Daedalus could not finish downloading and verifying the Mithril snapshot. Check your internet connection, then choose how to continue below.',
    description: 'Hint shown for PARTIAL_SYNC_DOWNLOAD_COMMAND_FAILED.',
  },
  partialSyncErrorConversionFailedTitle: {
    id: 'loading.mithrilPartialSync.error.conversionFailed.title',
    defaultMessage: '!!!Preparing the Mithril snapshot failed',
    description: 'Title shown when PARTIAL_SYNC_CONVERSION_FAILED is emitted.',
  },
  partialSyncErrorConversionFailedHint: {
    id: 'loading.mithrilPartialSync.error.conversionFailed.hint',
    defaultMessage:
      '!!!Daedalus downloaded the verified snapshot but could not prepare it for use. Choose how to continue below.',
    description: 'Hint shown for PARTIAL_SYNC_CONVERSION_FAILED.',
  },
  partialSyncErrorInsufficientDiskSpaceTitle: {
    id: 'loading.mithrilPartialSync.error.insufficientDiskSpace.title',
    defaultMessage: '!!!Not enough disk space for Mithril Sync',
    description:
      'Title shown when PARTIAL_SYNC_INSUFFICIENT_DISK_SPACE is emitted (disk-space preflight failed).',
  },
  partialSyncErrorInsufficientDiskSpaceHint: {
    id: 'loading.mithrilPartialSync.error.insufficientDiskSpace.hint',
    defaultMessage:
      '!!!Daedalus does not have enough free disk space to prepare the verified snapshot. The required and available amounts are shown in the error details. Free up space on the disk that stores your chain data, then retry Mithril Sync.',
    description:
      'Hint shown for PARTIAL_SYNC_INSUFFICIENT_DISK_SPACE. The needed/available GB figures come from the backend error message rendered by MithrilErrorView.',
  },
  partialSyncErrorMetadataUnavailableTitle: {
    id: 'loading.mithrilPartialSync.error.metadataUnavailable.title',
    defaultMessage: '!!!Checking the latest Mithril snapshot failed',
    description:
      'Title shown when Daedalus cannot resolve the latest verified Mithril snapshot metadata before or during Mithril Sync.',
  },
  partialSyncErrorMetadataUnavailableHint: {
    id: 'loading.mithrilPartialSync.error.metadataUnavailable.hint',
    defaultMessage:
      '!!!Daedalus could not read the latest verified snapshot details. Check your internet connection, then choose how to continue below.',
    description:
      'Hint shown when Daedalus cannot resolve the latest verified Mithril snapshot metadata before or during Mithril Sync.',
  },
  partialSyncRetry: {
    id: 'loading.mithrilPartialSync.error.retry',
    defaultMessage: '!!!Retry Mithril Sync (fast)',
    description: 'Recovery action label for retrying Mithril partial sync.',
  },
  partialSyncRestartNormally: {
    id: 'loading.mithrilPartialSync.error.restartNormally',
    defaultMessage: '!!!Restart Blockchain Sync (slow)',
    description:
      'Recovery action label for restarting Daedalus normally after partial sync failure.',
  },
  partialSyncWipeAndFullSync: {
    id: 'loading.mithrilPartialSync.error.wipeAndFullSync',
    defaultMessage: '!!!Wipe chain data and do full Mithril Sync',
    description:
      'Recovery action label for wiping chain data and doing a full Mithril Sync.',
  },
  partialSyncQuit: {
    id: 'loading.mithrilPartialSync.error.quit',
    defaultMessage: '!!!Quit Daedalus',
    description:
      'Defensive Quit fallback button shown on a partial-sync failure only when no recovery actions are available (so the overlay is never an unclosable dead-end).',
  },
  partialSyncCancelStoppingTooltip: {
    id: 'loading.mithrilPartialSync.progress.cancelStoppingTooltip',
    defaultMessage: '!!!Cancellation available once the node has stopped',
    description:
      'Tooltip explaining why the Cancel button is disabled while the Cardano node is still stopping (stopping-node phase).',
  },
  partialSyncStageVerifying: {
    id: 'loading.mithrilPartialSync.progress.stageVerifying',
    defaultMessage: '!!!Verifying snapshot...',
    description:
      'Step-indicator label for the verifying stage emitted during Mithril Sync.',
  },
  partialSyncStageConverting: {
    id: 'loading.mithrilPartialSync.progress.stageConverting',
    defaultMessage: '!!!Converting snapshot format...',
    description:
      'Step-indicator label for the converting stage emitted during Mithril Sync.',
  },
  partialSyncStageInstalling: {
    id: 'loading.mithrilPartialSync.progress.stageInstalling',
    defaultMessage: '!!!Installing snapshot...',
    description:
      'Step-indicator label for the installing stage emitted during Mithril Sync.',
  },
  partialSyncStartFailure: {
    id: 'loading.mithrilPartialSync.error.startFailure',
    defaultMessage: '!!!Unable to start Mithril Sync.',
    description:
      'Fallback message shown when a Mithril Sync start request is rejected.',
  },
});

export default messages;
