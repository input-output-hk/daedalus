import {
  CardanoSignedTxData,
  CardanoSignTransaction,
  CommonParams,
  Success,
  Unsuccessful,
} from '@trezor/connect';
import type {
  BugReportRequestHttpOptions,
  BugReportRequestPayload,
} from '../types/bug-report-request.types';
import type { GenerateFileMetaParams } from '../types/file-meta-request.types';
import type { GeneratePaperWalletParams } from '../types/paper-wallet-request.types';
import type {
  FileDialogRequestParams,
  OpenFileDialogResponseParams,
  SaveFileDialogResponseParams,
} from '../types/file-dialog.types';
import type { GenerateAddressPDFParams } from '../types/address-pdf-request.types';
import type { GenerateVotingPDFParams } from '../types/voting-pdf-request.types';
import type {
  NodeMetricsReply,
  NodeMetricsRequest,
} from '../types/node-metrics.types';
import type { GenerateCsvParams } from '../types/csv-request.types';
import type { GenerateQRCodeParams } from '../types/save-qrCode.types';
import type { CheckDiskSpaceResponse } from '../types/no-disk-space.types';
import type { LogFiles } from '../../renderer/app/types/LogTypes';
import type { GpuStatus } from '../../renderer/app/types/gpuStatus';
import type { ExportedByronWallet } from '../../renderer/app/types/walletExportTypes';
import type {
  MessageBody,
  StateSnapshotLogParams,
  WalletMigrationReportData,
} from '../types/logging.types';
import type { Locale } from '../types/locales.types';
import type {
  CheckFileExistsRequest,
  ClearDownloadLocalDataRequest,
  ClearDownloadLocalDataResponse,
  DeleteDownloadedFileRequest,
  DeleteDownloadedFileResponse,
  DownloadLocalDataRequest,
  DownloadLocalDataResponse,
  DownloadRequest,
  DownloadResponse,
  DownloadsLocalDataRequest,
  DownloadsLocalDataResponse,
  ResumeDownloadRequest,
  ResumeDownloadResponse,
  ReuseExistingDownloadRequest,
  ReuseExistingDownloadResponse,
} from '../types/downloadManager.types';
import type { StoreMessage } from '../types/electron-store.types';
import type { DataSignature } from '../cip30/wire';
import type {
  IntrospectAddressRequest,
  IntrospectAddressResponse,
} from '../types/address-introspection.types';
import type {
  DeviceType,
  HardwareConnectorActivation,
  HardwareExactTransaction,
  HardwareMessageRequest,
  HardwareWalletCardanoAdaAppResponse,
  HardwareWalletConnectionRequest,
  HardwareWalletExtendedPublicKeyRequest,
  HardwareWalletExtendedPublicKeyResponse,
  HardwareWalletTransportDeviceRequest,
  HardwareWalletTransportDeviceResponse,
  LedgerDevicePayload,
  LedgerSignTransactionRequest,
  LedgerSignTransactionResponse,
  TrezorDeviceErrorPayload,
  TrezorDevicePayload,
} from '../types/hardware-wallets.types';
import type {
  DRepAnchorPresence,
  DRepAnchorResult,
} from '../types/governance.types';
import type {
  Cip30WalletRequest,
  Cip30WalletResponse,
} from '../cip30/executor';
import type { Cip30TransactionReview } from '../cip30/review';
import type { Cip103BatchReview } from '../cip30/cip103Review';
import type { Cip8DataSignReview } from '../cardano/cip8';
import type {
  DappGrant,
  DappGrantLaunch,
  DappScope,
} from '../types/dapp.types';
import type {
  CollateralRendererRequest,
  CollateralSnapshot,
} from '../types/collateral.types';
import type {
  NativeApprovalResult,
  NativePreparedApproval,
  NativeTransactionAction,
} from '../transactions/nativePlan';
import type { TransactionReviewDisplay } from '../transactions/reviewDisplay';

/**
 * ======================= IPC CHANNELS API =========================
 * This is the ipc-api contract between main and renderer process
 * which defines channel names and their possible message types.
 * Complex types are referenced from common/types to keep this api readable.
 * ==================================================================
 */
export const GET_LOGS_CHANNEL = 'GET_LOGS_CHANNEL';
export type GetLogsRendererRequest = void;
export type GetLogsMainResponse = LogFiles;
export const COMPRESS_LOGS_CHANNEL = 'COMPRESS_LOGS_CHANNEL';
export type CompressLogsRendererRequest = {
  logs: LogFiles;
  compressedFileName: string;
};
export type CompressLogsMainResponse = string;
export const DOWNLOAD_LOGS_CHANNEL = 'DOWNLOAD_LOGS_CHANNEL';
export type DownloadLogsRendererRequest = {
  compressedLogsFilePath: string;
  destinationPath: string;
};
export type DownloadLogsMainResponse = void;
export const GET_GPU_STATUS_CHANNEL = 'GET_GPU_STATUS_CHANNEL';
export type GetGPUStatusRendererRequest = void;
export type GetGPUStatusMainResponse = GpuStatus;

// A Dojo build's network pulse: the readings of the local node's metrics the
// renderer has not seen.
export const NODE_METRICS_CHANNEL = 'NODE_METRICS_CHANNEL';
export type NodeMetricsRendererRequest = NodeMetricsRequest;
export type NodeMetricsMainResponse = NodeMetricsReply;

export const CLOSE_WINDOW_CHANNEL = 'close-window';
export type CloseWindowRendererRequest = void;
export type CloseWindowMainResponse = void;
export const RESIZE_WINDOW_CHANNEL = 'resize-window';
export type ResizeWindowRendererRequest = {
  width: number;
  height: number;
  animate: boolean;
};
export type ResizeWindowMainResponse = void;

/**
 * Channel for showing ui parts specified via constants
 */
export const SHOW_UI_PART_CHANNEL = 'SHOW_UI_PART_CHANNEL';
export type ShowUiPartMainRequest = string;
export type ShowUiPartRendererResponse = void;

/**
 * Channel for toggling ui parts specified via constants
 */
export const TOGGLE_UI_PART_CHANNEL = 'TOGGLE_UI_PART_CHANNEL';
export type ToggleUiPartMainRequest = string;
export type ToggleUiPartRendererResponse = void;

/**
 * Channel for checking the disk space available
 */
export const GET_DISK_SPACE_STATUS_CHANNEL = 'GetDiskSpaceStatusChannel';
export type GetDiskSpaceStatusRendererRequest = void;
export type GetDiskSpaceStatusMainResponse = CheckDiskSpaceResponse;

/**
 * Channel for checking the state directory path
 */
export const GET_STATE_DIRECTORY_PATH_CHANNEL = 'GetStateDirectoryPathChannel';
export type GetStateDirectoryPathRendererRequest = string | any;
export type GetStateDirectoryPathMainResponse = any;

/**
 * Channel for checking the desktop directory path
 */
export const GET_DESKTOP_DIRECTORY_PATH_CHANNEL =
  'GetDesktopDirectoryPathChannel';
export type GetDesktopDirectoryPathRendererRequest = void;
export type GetDesktopDirectoryPathMainResponse = string;

/**
 * Channel for checking the system locale
 */
export const GET_SYSTEM_LOCALE_CHANNEL = 'GetSystemLocaleChannel';
export type GetSystemLocaleRendererRequest = void;
export type GetSystemLocaleMainResponse = Locale;

/**
 * Channel for setting log state snapshot
 */
export const SET_STATE_SNAPSHOT_LOG_CHANNEL = 'SetStateSnapshotLogChannel';
export type SetStateSnapshotLogRendererRequest =
  | StateSnapshotLogParams
  | MessageBody;
export type SetStateSnapshotLogMainResponse = StateSnapshotLogParams;

/**
 * Channel for loading a base64 encoded asset from within the `source/renderer` folder
 */
export const LOAD_ASSET_CHANNEL = 'LoadAssetChannel';
export type LoadAssetRendererRequest = {
  fileName: string;
};
export type LoadAssetMainResponse = string;

/**
 * Channel for opening an external url in the default browser
 */
export const OPEN_EXTERNAL_URL_CHANNEL = 'OPEN_EXTERNAL_URL_CHANNEL';
export type OpenExternalUrlRendererRequest = string;
export type OpenExternalUrlMainResponse = void;

export const DAPP_BROWSER_OPEN_CHANNEL = 'DAPP_BROWSER_OPEN_CHANNEL';
export type DappBrowserDiagnosticsOpenRendererRequest = Readonly<{
  url: string;
  walletId: string;
  localName: string;
  captureConsole: boolean;
}>;
export type DappBrowserCatalogOpenRendererRequest = Readonly<{
  catalogId: string;
  localName: string;
  captureConsole: boolean;
}>;
export type DappBrowserOpenRendererRequest =
  | DappBrowserDiagnosticsOpenRendererRequest
  | DappBrowserCatalogOpenRendererRequest;
export type DappBrowserOpenMainResponse = void;

export const DAPP_BROWSER_CLOSE_CHANNEL = 'DAPP_BROWSER_CLOSE_CHANNEL';
export type DappBrowserCloseRendererRequest = void;
export type DappBrowserCloseMainResponse = void;

export const DAPP_BROWSER_STATUS_CHANNEL = 'DAPP_BROWSER_STATUS_CHANNEL';
export type DappBrowserStatusRendererRequest = void;
export type DappBrowserStatusMainResponse = Readonly<{
  isOpen: boolean;
  catalogAvailable: boolean;
  diagnosticsAvailable: boolean;
  consoleCaptureAvailable: boolean;
}>;

export const DAPP_BROWSER_STATE_CHANNEL = 'DAPP_BROWSER_STATE_CHANNEL';
export type DappBrowserStateMainRequest = boolean;
export type DappBrowserStateRendererResponse = void;

export const DAPP_CONNECTIONS_CHANNEL = 'DAPP_CONNECTIONS_CHANNEL';
export type DappConnectionIdentity = Readonly<{
  origin: string;
  walletId: string;
  networkGenesis: string;
  launch: DappGrantLaunch;
}>;
export type DappConnectionScope = Extract<
  DappScope,
  'governance-key-disclosure' | 'account-public-key-disclosure'
>;
export type DappConnectionsRendererRequest =
  | Readonly<{ type: 'list' | 'repair' }>
  | Readonly<{
      type: 'disconnect' | 'forget';
      identity: DappConnectionIdentity;
    }>
  | Readonly<{
      type: 'revoke-scope';
      identity: DappConnectionIdentity;
      scope: DappConnectionScope;
    }>
  | Readonly<{ type: 'remove-wallet'; walletId: string }>
  | Readonly<{ type: 'prune-wallets'; walletIds: readonly string[] }>;
export type DappConnectionsMainResponse = Readonly<{
  corrupt: boolean;
  grants: readonly DappGrant[];
}>;

export const DAPP_COLLATERAL_CHANNEL = 'DAPP_COLLATERAL_CHANNEL';
export type DappCollateralRendererRequest = CollateralRendererRequest;
export type DappCollateralMainResponse = CollateralSnapshot;

export const WALLET_INPUT_SELECTION_CHANNEL = 'WALLET_INPUT_SELECTION_CHANNEL';
export type WalletInputSelectionRendererRequest = Readonly<{
  walletId: string;
}>;
export type WalletInputSelectionMainResponse = Readonly<{
  preferred_collateral: readonly Readonly<{ id: string; index: number }>[];
}>;

export const WALLET_APPROVAL_RENDER_CHANNEL = 'WALLET_APPROVAL_RENDER_CHANNEL';
export type DappConsentKind =
  | 'connection'
  | 'key-disclosure'
  | 'data-sign'
  | 'transaction-sign'
  | 'transaction-submit'
  | 'batch-sign'
  | 'batch-submit';
type DappConsentIdentity = Readonly<{
  requestId: string;
  walletId: string;
  origin: string;
  walletName: string;
  networkName: string;
  scopes: readonly string[];
  extensions: readonly number[];
}>;
export type TransactionAuthorization =
  | Readonly<{ kind: 'software' }>
  | Readonly<{ kind: 'hardware'; vendor: 'ledger' | 'trezor' }>
  | Readonly<{ kind: 'none' }>;
export type DappConsentPresentation = DappConsentIdentity &
  (
    | Readonly<{ kind: 'connection' }>
    | Readonly<{
        kind: 'key-disclosure';
        requiresPassphrase?: boolean;
      }>
    | Readonly<{
        kind: 'transaction-sign';
        authorization: TransactionAuthorization;
        review: Cip30TransactionReview;
        canSubmit: boolean;
      }>
    | Readonly<{
        kind: 'transaction-submit';
        authorization: TransactionAuthorization;
        review: Cip30TransactionReview;
      }>
    | Readonly<{
        kind: 'batch-sign' | 'batch-submit';
        authorization: TransactionAuthorization;
        review: Cip103BatchReview;
      }>
    | Readonly<{ kind: 'data-sign'; review: Cip8DataSignReview }>
  );
export type NativeTransactionAcknowledgement =
  | 'flight-mainnet-funds'
  | 'undelegation-network-support'
  | 'undelegation-rewards';
export type NativeTransactionPresentation = Readonly<{
  kind: 'native-transaction';
  requestId: string;
  walletId: string;
  attemptId: string;
  walletName: string;
  networkName: string;
  action: NativeTransactionAction;
  authorization: Exclude<TransactionAuthorization, Readonly<{ kind: 'none' }>>;
  collection: 'single' | 'migration';
  destinationWalletName?: string;
  acknowledgements: readonly NativeTransactionAcknowledgement[];
  items: readonly (
    | Readonly<{ kind: 'exact-cbor'; review: Cip30TransactionReview }>
    | Readonly<{
        kind: 'native-plan';
        display: TransactionReviewDisplay;
        planCbor: string;
        planDigest: string;
      }>
  )[];
}>;
export type WalletApprovalPresentation =
  | DappConsentPresentation
  | NativeTransactionPresentation;
export type WalletApprovalResult =
  | NativeApprovalResult
  | Readonly<{ status: 'signed'; transactionIds: readonly string[] }>;
export type WalletApprovalProgressPhase =
  | 'signing'
  | 'waiting-for-device'
  | 'submitting';
export type WalletApprovalRenderMainRequest =
  | Readonly<{ type: 'present'; request: WalletApprovalPresentation }>
  | Readonly<{
      type: 'progress';
      requestId: string;
      phase: WalletApprovalProgressPhase;
      itemIndex?: number;
      submissionAuthorized: boolean;
    }>
  | Readonly<{
      type: 'terminal';
      requestId: string;
      result?: WalletApprovalResult;
    }>;
export type WalletApprovalRenderRendererResponse = Readonly<{
  requestId: string;
  approved: boolean;
  passphrase?: string;
  submit?: true;
}> | void;
export const WALLET_TRANSACTION_APPROVAL_CHANNEL =
  'WALLET_TRANSACTION_APPROVAL_CHANNEL';
export type WalletTransactionApprovalRendererRequest =
  | Readonly<{
      type: 'request-native';
      attemptId: string;
      walletId: string;
      network: NativePreparedApproval['network'];
      prepared: NativePreparedApproval;
    }>
  | Readonly<{ type: 'cancel-native'; attemptId: string; requestId?: string }>
  | Readonly<{
      type: 'commit-native-submission';
      attemptId: string;
      requestId: string;
    }>
  | Readonly<{
      type: 'progress';
      requestId: string;
      phase: WalletApprovalProgressPhase;
      itemIndex?: number;
    }>;
export type WalletTransactionApprovalMainResponse = Readonly<{
  status: 'accepted' | 'stale' | 'submission-authorized';
  requestId?: string;
  bindingDigest?: string;
  result?: NativeApprovalResult;
}>;
export const NATIVE_TRANSACTION_EXECUTE_CHANNEL =
  'NATIVE_TRANSACTION_EXECUTE_CHANNEL';
export type NativeTransactionExecuteMainRequest =
  | Readonly<{
      type: 'execute';
      attemptId: string;
      requestId: string;
      bindingDigest: string;
      passphrase?: string;
    }>
  | Readonly<{ type: 'cancel'; attemptId: string; requestId: string }>;
export type NativeTransactionExecuteRendererResponse = NativeApprovalResult;

export const DAPP_CIP30_WALLET_CHANNEL = 'DAPP_CIP30_WALLET_CHANNEL';
export type DappCip30WalletMainRequest = Cip30WalletRequest;
export type DappCip30WalletRendererResponse = Cip30WalletResponse;

/**
 * Channel for opening a local directory in the default desktop explorer
 */
export const OPEN_LOCAL_DIRECTORY_CHANNEL = 'OpenLocalDirectoryChannel';
export type OpenLocalDirectoryRendererRequest = string;
export type OpenLocalDirectoryMainResponse = void;

/**
 * Channel to send bug report requests
 */
export const SUBMIT_BUG_REPORT_REQUEST_CHANNEL =
  'SUBMIT_BUG_REPORT_REQUEST_CHANNEL';
export type SubmitBugReportRendererRequest = {
  httpOptions: BugReportRequestHttpOptions;
  requestPayload?: BugReportRequestPayload;
};
export type SubmitBugReportRequestMainResponse = void;

/**
 * Channel to rebuild the electron application menu after the language setting changes
 */
export enum WalletSettingsStateEnum {
  hidden = 'hidden',
  disabled = 'disabled',
  enabled = 'enabled',
}

export const REBUILD_APP_MENU_CHANNEL = 'REBUILD_APP_MENU_CHANNEL';
export type RebuildAppMenuRendererRequest = {
  isNavigationEnabled: boolean;
  walletSettingsState: WalletSettingsStateEnum;
};
export type RebuildAppMenuMainResponse = void;

/**
 * Channel to generate file blob
 */
export const GENERATE_FILE_META_CHANNEL = 'GENERATE_FILE_META_CHANNEL';
export type GenerateFileMetaRendererRequest = GenerateFileMetaParams;
export type GenerateFileMetaMainResponse = any;

/**
 * Channel to generate and save a paper wallet certificate
 */
export const GENERATE_PAPER_WALLET_CHANNEL = 'GENERATE_PAPER_WALLET_CHANNEL';
export type GeneratePaperWalletRendererRequest = GeneratePaperWalletParams;
export type GeneratePaperWalletMainResponse = void;

/**
 * Channel to generate and save a share address PDF
 */
export const GENERATE_ADDRESS_PDF_CHANNEL = 'GENERATE_ADDRESS_PDF_CHANNEL';
export type GenerateAddressPDFRendererRequest = GenerateAddressPDFParams;
export type GenerateAddressPDFMainResponse = void;

/**
 * Channel to generate and save a share voting PDF
 */
export const GENERATE_VOTING_PDF_CHANNEL = 'GENERATE_VOTING_PDF_CHANNEL';
export type GenerateVotingPDFRendererRequest = GenerateVotingPDFParams;
export type GenerateVotingPDFMainResponse = void;

/**
 * Channel to generate and save a csv file
 */
export const GENERATE_CSV_CHANNEL = 'GENERATE_CSV_CHANNEL';
export type GenerateCsvRendererRequest = GenerateCsvParams;
export type GenerateCsvMainResponse = void;

/**
 * Channel to generate and save a QR code
 */
export const GENERATE_QRCODE_CHANNEL = 'GENERATE_QRCODE_CHANNEL';
export type GenerateQRCodeRendererRequest = GenerateQRCodeParams;
export type GenerateQRCodeMainResponse = void;

/**
 * Channel where renderer can ask main process to export wallets
 */
export const EXPORT_WALLETS_CHANNEL = 'EXPORT_WALLETS_CHANNEL';

export type ExportWalletsRendererRequest = {
  exportSourcePath: string;
  locale: string;
};
export type ExportWalletsMainResponse = {
  wallets: Array<ExportedByronWallet>;
  errors: string;
};

/**
 * Channel for generating wallet migration report
 */
export const GENERATE_WALLET_MIGRATION_REPORT_CHANNEL =
  'GENERATE_WALLET_MIGRATION_REPORT_CHANNEL';
export type GenerateWalletMigrationReportRendererRequest =
  WalletMigrationReportData;
export type GenerateWalletMigrationReportMainResponse = void;

/**
 * Channel for generating wallet migration report
 */
export const GET_WASM_BINARY_CHANNEL = 'GET_WASM_BINARY_CHANNEL';
export type getRecoveryWalletIdRendererRequest = Array<string>;
export type getRecoveryWalletIdMainResponse = string;

/**
 * Channel for showing open dialog
 */
export const SHOW_OPEN_DIALOG_CHANNEL = 'SHOW_OPEN_DIALOG_CHANNEL';
export type ShowOpenDialogRendererRequest = FileDialogRequestParams;
export type ShowOpenDialogMainResponse = OpenFileDialogResponseParams;

/**
 * Channel for showing save dialog
 */
export const SHOW_SAVE_DIALOG_CHANNEL = 'SHOW_SAVE_DIALOG_CHANNEL';
export type ShowSaveDialogRendererRequest = FileDialogRequestParams;
export type ShowSaveDialogMainResponse = SaveFileDialogResponseParams;

/**
 * Channel for electron-store
 */
export const ELECTRON_STORE_CHANNEL = 'ELECTRON_STORE_CHANNEL';
export type ElectronStoreMessage = StoreMessage;

/**
 * Channel for requesting a new download
 */
export const REQUEST_DOWNLOAD = 'REQUEST_DOWNLOAD';
export type DownloadRendererRequest = DownloadRequest;
export type DownloadMainResponse = DownloadResponse;

/**
 * Channel for resuming an existing download
 */
export const RESUME_DOWNLOAD = 'RESUME_DOWNLOAD';
export type ResumeDownloadRendererRequest = ResumeDownloadRequest;
export type ResumeDownloadMainResponse = ResumeDownloadResponse | void;

/**
 * Channel for resuming an existing download
 */
export const DELETE_DOWNLOADED_FILE = 'DELETE_DOWNLOADED_FILE';
export type DeleteDownloadedFileRendererRequest = DeleteDownloadedFileRequest;
export type DeleteDownloadedFileMainResponse =
  DeleteDownloadedFileResponse | void;

/**
 * Channel for initiating the download manager
 */
export const GET_DOWNLOAD_LOCAL_DATA = 'GET_DOWNLOAD_LOCAL_DATA';
export type DownloadLocalDataRendererRequest = DownloadLocalDataRequest;
export type DownloadLocalDataMainResponse = DownloadLocalDataResponse;

/**
 * Channel for initiating the download manager
 */
export const GET_DOWNLOADS_LOCAL_DATA = 'GET_DOWNLOADS_LOCAL_DATA';
export type DownloadsLocalDataRendererRequest =
  DownloadsLocalDataRequest | void;
export type DownloadsLocalDataMainResponse = DownloadsLocalDataResponse | void;

/**
 * Channel for initiating the download manager
 */
export const CLEAR_DOWNLOAD_LOCAL_DATA = 'CLEAR_DOWNLOAD_LOCAL_DATA';
export type ClearDownloadLocalDataRendererRequest =
  ClearDownloadLocalDataRequest;
export type ClearDownloadLocalDataMainResponse = ClearDownloadLocalDataResponse;

/**
 * Channel for checking if the downloaded file still exists
 */
export const CHECK_FILE_EXISTS = 'CHECK_FILE_EXISTS';
export type CheckFileExistsRendererRequest = CheckFileExistsRequest;
export type CheckFileExistsMainResponse = boolean;

/**
 * Channel for adopting an installer that is already in the download
 * directory when its SHA-256 equals the expected hash
 */
export const REUSE_EXISTING_DOWNLOAD = 'REUSE_EXISTING_DOWNLOAD';
export type ReuseExistingDownloadRendererRequest = ReuseExistingDownloadRequest;
export type ReuseExistingDownloadMainResponse = ReuseExistingDownloadResponse;

/**

 * Channel for quitting Daedalus and installing update
 */
export const MANAGE_APP_UPDATE = 'MANAGE_APP_UPDATE';
export type ManageAppUpdateRendererRequest = {
  filePath: string;
  hash: string;
};
export type ManageAppUpdateMainResponse = {
  status: 'progress' | 'success' | 'error';
  data: {
    message?: string;
    progress?: number;
    code?: number;
    error?: Error;
    info?: Record<string, any>;
  };
};
export type DeriveXpubRendererRequestType = {
  parentXpubHex: string;
  lastIndex: number;
  derivationScheme: number;
};
export type StakingBlockchainPointer = {
  blockIndex: number;
  txIndex: number;
  certificateIndex: number;
};
export type deriveAddressRendererRequestType = {
  devicePath: string | null | undefined;
  addressType: number;
  networkId: number;
  protocolMagic: number;
  spendingPathStr: string;
  stakingPathStr: string | null | undefined;
  isTrezor: boolean;
};
export type showAddressRendererRequestType = {
  devicePath: string | null | undefined;
  addressType: number;
  networkId: number;
  protocolMagic: number;
  spendingPathStr: string;
  stakingPathStr: string | null | undefined;
  isTrezor: boolean;
};

/**
 * Channel for introspecting an address
 */
export const INTROSPECT_ADDRESS_CHANNEL = 'INTROSPECT_ADDRESS_CHANNEL';
export type IntrospectAddressRendererRequest = IntrospectAddressRequest;
export type IntrospectAddressMainResponse = IntrospectAddressResponse;

/**
 * Channels for connecting / interacting with Hardware Wallet devices
 */

export const GET_HARDWARE_WALLET_TRANSPORT_CHANNEL =
  'GET_HARDWARE_WALLET_TRANSPORT_CHANNEL';
export type getHardwareWalletTransportRendererRequest =
  HardwareWalletTransportDeviceRequest;
export type getHardwareWalletTransportMainResponse =
  HardwareWalletTransportDeviceResponse;
export const GET_EXTENDED_PUBLIC_KEY_CHANNEL =
  'GET_EXTENDED_PUBLIC_KEY_CHANNEL';
export type getExtendedPublicKeyRendererRequest =
  HardwareWalletExtendedPublicKeyRequest;
export type getExtendedPublicKeyMainResponse =
  HardwareWalletExtendedPublicKeyResponse;
export const GET_CARDANO_ADA_APP_CHANNEL = 'GET_CARDANO_ADA_APP_CHANNEL';
export type getCardanoAdaAppRendererRequest = {
  path: string | null | undefined;
  product?: string;
};
export type getCardanoAdaAppMainResponse = HardwareWalletCardanoAdaAppResponse;
export const GET_HARDWARE_WALLET_CONNECTION_CHANNEL =
  'GET_HARDWARE_WALLET_CONNECTION_CHANNEL';
export type getHardwareWalletConnectionMainRequest =
  HardwareWalletConnectionRequest;
export type getHardwareWalletConnectionRendererResponse =
  | LedgerDevicePayload
  | TrezorDevicePayload
  | TrezorDeviceErrorPayload;
export const SIGN_TRANSACTION_LEDGER_CHANNEL =
  'SIGN_TRANSACTION_LEDGER_CHANNEL';
export type signTransactionLedgerRendererRequest = LedgerSignTransactionRequest;
export type signTransactionLedgerMainResponse = LedgerSignTransactionResponse;
export const SIGN_TRANSACTION_TREZOR_CHANNEL =
  'SIGN_TRANSACTION_TREZOR_CHANNEL';
export type signTransactionTrezorRendererRequest = CommonParams &
  CardanoSignTransaction;
export type signTransactionTrezorMainResponse =
  | Success<CardanoSignedTxData>
  | Unsuccessful;
export const SIGN_EXACT_HARDWARE_TRANSACTION_CHANNEL =
  'SIGN_EXACT_HARDWARE_TRANSACTION_CHANNEL';
export type SignExactHardwareTransactionRendererRequest = Readonly<{
  walletId: string;
  vendor: DeviceType;
  ledgerPath?: string;
  exact: HardwareExactTransaction;
}>;
export type SignExactHardwareTransactionMainResponse = Readonly<{
  witnessSetCbor: string;
  signedTransactionCbor: string;
}>;
export const VERIFY_HARDWARE_TRANSACTION_CHANNEL =
  'VERIFY_HARDWARE_TRANSACTION_CHANNEL';
export type VerifyHardwareTransactionRequest = Readonly<{
  walletId: string;
  vendor: DeviceType;
  unsignedTransaction: string;
  signedTransaction: string;
  signerPaths: readonly (readonly number[])[];
}>;
export const SIGN_EXACT_HARDWARE_MESSAGE_CHANNEL =
  'SIGN_EXACT_HARDWARE_MESSAGE_CHANNEL';
export type SignExactHardwareMessageRendererRequest = Readonly<{
  vendor: DeviceType;
  ledgerPath?: string;
  capability: HardwareConnectorActivation;
  message: HardwareMessageRequest;
}>;
export type SignExactHardwareMessageMainResponse = DataSignature;
export const GET_INIT_TREZOR_CONNECT_CHANNEL =
  'GET_INIT_TREZOR_CONNECT_CHANNEL';
export type handleInitTrezorConnectRendererRequest = void;
export type handleInitTrezorConnectMainResponse = void;
export const GET_INIT_LEDGER_CONNECT_CHANNEL =
  'GET_INIT_LEDGER_CONNECT_CHANNEL';
export type handleInitLedgerConnectRendererRequest = void;
export type handleInitLedgerConnectMainResponse = void;
export const DERIVE_XPUB_CHANNEL = 'DERIVE_XPUB_CHANNEL';
export type deriveXpubRendererRequest = DeriveXpubRendererRequestType;
export type deriveXpubMainResponse = string;
export const RESET_ACTION_TREZOR_CHANNEL = 'RESET_ACTION_TREZOR_CHANNEL';
export type resetTrezorActionRendererRequest = void;
export type resetTrezorActionMainResponse = void;
export const DERIVE_ADDRESS_CHANNEL = 'DERIVE_ADDRESS_CHANNEL';
export type deriveAddressRendererRequest = deriveAddressRendererRequestType;
export type deriveAddressMainResponse = string;
export const SHOW_ADDRESS_CHANNEL = 'SHOW_ADDRESS_CHANNEL';
export type showAddressRendererRequest = showAddressRendererRequestType;
export type showAddressMainResponse = void;
export const TOGGLE_RTS_FLAGS_MODE_CHANNEL = 'TOGGLE_RTS_FLAGS_MODE_CHANNEL';
export type ToggleRTSFlagsModeRendererRequest = void;
export type ToggleRTSFlagsModeMainResponse = void;
export const DEVICE_NOT_CONNECTED = 'DEVICE_NOT_CONNECTED';
export const WAIT_FOR_LEDGER_DEVICES = 'WAIT_FOR_LEDGER_DEVICES';
export type waitForLedgerDevicesRequest = void;
export type waitForLedgerDevicesResponse = LedgerDevicePayload;

// ========== WATCHDOG IPC CHANNELS ==========

// Poll: renderer requests current WatchdogState snapshot (every 2s)
export const GET_CACHED_BACKEND_STATUS_CHANNEL =
  'GET_CACHED_BACKEND_STATUS_CHANNEL';
export type GetCachedBackendStatusRendererRequest = void;
// Import WatchdogState from watchdog.types — but since api.ts uses inline types,
// define the response type as a re-export of WatchdogState:
export type { WatchdogState } from '../types/watchdog.types';
export type GetCachedBackendStatusMainResponse =
  import('../types/watchdog.types').WatchdogState;

// Command: renderer sends MithrilCommand to main (forwarded to watchdog)
export const MITHRIL_COMMAND_CHANNEL = 'MITHRIL_COMMAND_CHANNEL';
export type MithrilCommandRendererRequest =
  import('../types/watchdog.types').MithrilCommand;
export type MithrilCommandMainResponse = void;

// Push: main → renderer mithril_progress events
export const MITHRIL_PROGRESS_CHANNEL = 'MITHRIL_PROGRESS_CHANNEL';
export type MithrilProgressMainRequest =
  import('../types/watchdog.types').MithrilProgress;
export type MithrilProgressRendererResponse = void;

// Push: main → renderer mithril_status events
export const MITHRIL_STATUS_CHANNEL = 'MITHRIL_STATUS_CHANNEL';
export type MithrilStatusMainRequest = { phase: string };
export type MithrilStatusRendererResponse = void;

// Push: main → renderer each time the wallet reports ready
export const WALLET_PORT_CHANNEL = 'WALLET_PORT_CHANNEL';
export type WalletPortMainRequest = {
  port: number;
  ca: number[];
  cert: number[];
  key: number[];
};
export type WalletPortRendererResponse = void;

// Request: renderer asks for the connection details of a ready wallet.
// The response is null until a wallet reports ready after the latest node start.
export const GET_WALLET_CONNECTION_CHANNEL = 'GET_WALLET_CONNECTION_CHANNEL';
export type GetWalletConnectionRendererRequest = void;
export type GetWalletConnectionMainResponse = WalletPortMainRequest | null;

// Push: main → renderer node_startup_status events
export const NODE_STARTUP_STATUS_CHANNEL = 'NODE_STARTUP_STATUS_CHANNEL';
export type NodeStartupStatusMainRequest = { phase: string };
export type NodeStartupStatusRendererResponse = void;

// Push: main → renderer node_block_sync_progress events
export const NODE_BLOCK_SYNC_PROGRESS_CHANNEL =
  'NODE_BLOCK_SYNC_PROGRESS_CHANNEL';
export type NodeBlockSyncProgressMainRequest = {
  kind: string;
  progress: number;
};
export type NodeBlockSyncProgressRendererResponse = void;

// Push: main → renderer when watchdog emits stopped (clean shutdown)
export const WATCHDOG_STOPPED_CHANNEL = 'WATCHDOG_STOPPED_CHANNEL';
export type WatchdogStoppedMainRequest = void;
export type WatchdogStoppedRendererResponse = void;

// Push: main → renderer when Daedalus starts stopping the backend, to quit or
// for a restart the user asked for, and as that stop progresses
export const BACKEND_STOP_STATUS_CHANNEL = 'BACKEND_STOP_STATUS_CHANNEL';
export type BackendStopStatusMainRequest = {
  quitting: boolean;
  restart: import('../types/watchdog.types').RequestedRestart | null;
  progress: import('../types/watchdog.types').BackendStopProgress | null;
};
export type BackendStopStatusRendererResponse = void;

// Chain storage: renderer asks main to validate a candidate path
export const VALIDATE_CHAIN_STORAGE_CHANNEL = 'VALIDATE_CHAIN_STORAGE_CHANNEL';
export type ValidateChainStorageRendererRequest = { path: string };
export type ValidateChainStorageMainResponse =
  import('../types/watchdog.types').ChainStorageValidation;

// Chain storage: renderer asks main to apply a new chain path and restart watchdog
export const CONFIRM_CHAIN_STORAGE_CHANNEL = 'CONFIRM_CHAIN_STORAGE_CHANNEL';
// rebuild: a rebuild of the chain data in that location follows the change,
// confirmed together with it
export type ConfirmChainStorageRendererRequest = {
  customPath: string | null;
  rebuild?: boolean;
};
export type ConfirmChainStorageMainResponse = void;

/**
 * ====================== GOVERNANCE IPC CHANNELS ======================
 * Channels for DRep governance data.
 * =====================================================================
 */

export const GOVERNANCE_DREP_ANCHOR_CHANNEL = 'GOVERNANCE_DREP_ANCHOR_CHANNEL';
export type GovernanceDRepAnchorRendererRequest = DRepAnchorPresence;
export type GovernanceDRepAnchorMainResponse = DRepAnchorResult;
