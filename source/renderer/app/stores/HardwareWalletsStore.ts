import { observable, action, runInAction, computed } from 'mobx';
import {
  get,
  map,
  find,
  includes,
  last,
  sortBy,
  filter,
  cloneDeep,
} from 'lodash';
import semver from 'semver';
import { blake2b } from 'blakejs';
import { str_to_path } from '@cardano-foundation/ledgerjs-hw-app-cardano/dist/utils/address';
import {
  TransactionSigningMode,
  AddressType,
  utils as ledgerUtils,
} from '@cardano-foundation/ledgerjs-hw-app-cardano';
import Store from './lib/Store';
import { repairHardwareWalletPairing } from '../services/HardwareWalletRepairService';
import Request from './lib/LocalizedRequest';
import type { WalletSendLease } from './TransactionsStore';
import Wallet, { HwDeviceStatuses, WalletUnits } from '../domains/Wallet';
import { GenericApiError } from '../api/common/errors';
import WalletAddress from '../domains/WalletAddress';
import { toJS } from '../../../common/utils/helper';
import { isLedgerUserRejection } from '../../../common/utils/ledgerErrors';
import {
  SHELLEY_PURPOSE_INDEX,
  ADA_COIN_TYPE,
  MINIMAL_TREZOR_FIRMWARE_VERSION,
  MINIMAL_LEDGER_FIRMWARE_VERSION,
  MINIMAL_CARDANO_APP_VERSION,
  isHardwareWalletSupportEnabled,
  isTrezorEnabled,
  isLedgerEnabled,
  getHardwareWalletsNetworkConfig,
} from '../config/hardwareWalletsConfig';
import { DEVICE_NOT_CONNECTED } from '../../../common/ipc/api';
import { TIME_TO_LIVE } from '../config/txnsConfig';
import { LOVELACES_PER_ADA } from '../config/numbersConfig';
import {
  getHardwareWalletTransportChannel,
  getExtendedPublicKeyChannel,
  getCardanoAdaAppChannel,
  getHardwareWalletConnectionChannel,
  signTransactionLedgerChannel,
  signTransactionTrezorChannel,
  signExactHardwareTransactionChannel,
  signExactHardwareMessageChannel,
  verifyHardwareTransactionChannel,
  handleInitTrezorConnectChannel,
  handleInitLedgerConnectChannel,
  resetTrezorActionChannel,
  deriveAddressChannel,
  showAddressChannel,
  waitForLedgerDevicesToConnectChannel,
} from '../ipc/getHardwareWalletChannel';
import {
  toLedgerInput,
  toLedgerOutput,
  toLedgerCertificate,
  toLedgerWithdrawal,
  toLedgerAuxiliaryData,
} from '../utils/shelleyLedger';
import {
  toTxInput,
  toTxOutput,
  toTxCertificate,
  toTxWithdrawal,
  toTxWitness,
  toTxBody,
  toTxVotingAux,
  getTxCBOR,
} from '../utils/dataSerialization';
import {
  toTrezorInput,
  toTrezorOutput,
  toTrezorCertificate,
  toTrezorWithdrawal,
  toTrezorAuxiliaryData,
  TrezorTransactionSigningMode,
} from '../utils/shelleyTrezor';
import {
  DeviceModels,
  DeviceTypes,
  DeviceEvents,
  TrezorDevicePayload,
  LedgerDevicePayload,
  HARDWARE_CONNECTOR_MATRIX_REVISION,
  hardwareConnectorRowId,
} from '../../../common/types/hardware-wallets.types';
import { formattedAmountToLovelace } from '../utils/formatters';
import {
  TransactionStates,
  TransactionWithdrawal,
} from '../domains/WalletTransaction';
import {
  CERTIFICATE_TYPE,
  CATALYST_VOTING_REGISTRATION_TYPE,
  getParamsFromPath,
  CachedDeriveXpubFactory,
  deriveXpub,
  bech32EncodePublicKey,
} from '../utils/hardwareWalletUtils';
import type { HwDeviceStatus } from '../domains/Wallet';
import type {
  CoinSelectionsPaymentRequestType,
  CoinSelectionsDelegationRequestType,
  CreateExternalTransactionResponse,
  CoinSelectionsResponse,
  VotingDataType,
  ConstructTransactionData,
} from '../api/transactions/types';
import type {
  NativeTransactionAction,
  NativeApprovalResult,
} from '../../../common/transactions/nativePlan';
import { reconcileTransactionContext } from '../../../common/cardano/transactionContext';
import type { TransactionContextSnapshot } from '../../../common/cardano/transactionContext';
import {
  bindPaymentChange,
  prepareHardwareTransaction,
} from '../utils/hardwareWalletTransaction';
import type { DappNetwork } from '../api/transactions/dappBackend';
import type {
  SetHardwareWalletLocalDataRequestType,
  SetHardwareWalletDeviceRequestType,
} from '../api/utils/localStorage';
import type {
  TransportDevice,
  LedgerModel,
  TrezorModel,
  HardwareWalletExtendedPublicKeyResponse,
  HardwareWalletConnectionRequest,
  Witness,
  TrezorWitness,
  DeviceType,
  HardwareTransactionCapability,
  HardwareTransactionPreparation,
  HardwareConnectorActivation,
  HardwareConnectorCapabilityEvidence,
  HardwareMessageRequest,
} from '../../../common/types/hardware-wallets.types';
import { logger } from '../utils/logging';
import {
  hardwareTransactionError,
  traceHardwareTransaction,
} from '../../../common/utils/hardwareTransactionLogging';
import { EventCategories } from '../analytics';
import {
  HardwareWalletDevicesType,
  HardwareWalletLocalData,
  HardwareWalletsLocalData,
  UnpairedHardwareWalletData,
} from '../types/localDataTypes';

type PreparedExactPayment = Readonly<{
  unsignedTransaction: string;
  coinSelection: Readonly<CoinSelectionsResponse>;
  network: DappNetwork;
  snapshot: TransactionContextSnapshot;
  preparation: Extract<HardwareTransactionPreparation, { status: 'ready' }>;
}>;

export type TxSignRequestTypes = {
  coinSelection: CoinSelectionsResponse;
  paymentRequest?: Readonly<CoinSelectionsPaymentRequestType>;
  exactPayment?: {
    unsignedTransaction: string;
    constructionData: ConstructTransactionData['data'];
    isCollateralPreparation: boolean;
    signedTransaction?: string;
    payment?: Readonly<{ address: string; amount: string }>;
  };
};
export type ByronEncodeSignedTransactionRequest = {
  txDataHex: string;
  witnesses: Array<ByronSignedTransactionWitnesses>;
};
export type ByronSignedTransactionWitnesses = {
  signature: string;
  xpub: HardwareWalletExtendedPublicKeyResponse;
};
export type AddressVerificationCheckStatus = 'valid' | 'invalid' | 'reverify';
export type TempAddressToVerify = {
  address: WalletAddress;
  path: string | null | undefined;
  isTrezor: boolean;
};
export const AddressVerificationCheckStatuses: {
  VALID: string;
  INVALID: string;
  REVERIFY: string;
} = {
  VALID: 'valid',
  INVALID: 'invalid',
  REVERIFY: 'reverify',
};
const CARDANO_ADA_APP_POLLING_INTERVAL = 1000;

const dappHardwareCapability = (
  vendor: DeviceType,
  rowId = `${vendor}-signTx`,
  enabled = false
): HardwareTransactionCapability =>
  Object.freeze({
    matrixRevision: HARDWARE_CONNECTOR_MATRIX_REVISION,
    artifactId:
      vendor === DeviceTypes.LEDGER
        ? 'ledger-8.0.0-candidate'
        : 'trezor-connect-9.7.2',
    rowId,
    vendor,
    staticallyRepresentable: true,
    staticGatesPassed: true,
    physicalCertified: enabled,
    productEnabled: enabled,
    familyDispositions: Object.freeze({}),
  });

const dappHardwareConnectorCapability = (
  vendor: DeviceType,
  model: string,
  version: string
): HardwareConnectorCapabilityEvidence => {
  const minimumVersion =
    vendor === DeviceTypes.LEDGER
      ? MINIMAL_CARDANO_APP_VERSION
      : MINIMAL_TREZOR_FIRMWARE_VERSION;
  const supported =
    semver.valid(version) !== null && semver.gte(version, minimumVersion);
  return Object.freeze({
    matrixRevision: HARDWARE_CONNECTOR_MATRIX_REVISION,
    rowId: hardwareConnectorRowId(vendor, model, version),
    vendor,
    model,
    ...(vendor === DeviceTypes.LEDGER
      ? { appVersion: version }
      : { firmwareVersion: version }),
    certifiedExtensions: Object.freeze(supported ? [95, 104] : []),
    physicalCertified: supported,
  });
};

interface ResetInitiatedConnectionArgs {
  isAborted: boolean;
}

interface FindAssociatedWalletByExtendedPublicKeyArgs {
  extendedPublicKey: HardwareWalletExtendedPublicKeyResponse;
}

interface DeletePendingDeviceWithGivenPathArgs {
  path: string;
}

interface DiscardConnectedDeviceAndReInitiateTransactionArgs {
  walletId?: string;
}

interface ProceedWithTransactionAfterConnectingDeviceArgs {
  isTrezor: boolean;
  walletId?: string;
  deviceId?: string;
  devicePath?: string;
}

interface DiscardConnectedDeviceAndReInitiateAddressVerificationArgs {
  address: WalletAddress;
  walletId?: string;
}

interface ProceedWithAddressVerificationAfterConnectingDeviceArgs {
  address: WalletAddress;
  devicePath?: string;
  isTrezor: boolean;
  walletId: string;
}

interface HandleAssociatedWalletArgs {
  address?: WalletAddress | null;
  associatedWallet: Wallet;
  expectedWalletId?: string;
  extendedPublicKey: HardwareWalletExtendedPublicKeyResponse;
  path?: string;
}

interface CreateNewWalletForRecognizedPendingDeviceArgs {
  extendedPublicKey: HardwareWalletExtendedPublicKeyResponse;
  walletName?: string;
  path?: string;
}

interface IdentifyAndHandleAssociatedWalletArgs {
  address?: WalletAddress;
  path?: string;
  expectedWalletId?: string;
}

const { network, isDev } = global.environment;
const hardwareWalletsNetworkConfig = getHardwareWalletsNetworkConfig(network);

interface CardanoAdaAppPoller {
  stop: () => void;
  isRunning: () => boolean;
}

type VotingTransactionOwner = Readonly<{
  cancel: () => void;
  invalidate: () => void;
}>;

export default class HardwareWalletsStore extends Store {
  private walletSendLease?: WalletSendLease;
  private transactionGeneration = 0;
  private nativePaymentOwner?: AbortController;
  private votingTransactionOwner?: VotingTransactionOwner;
  private exactSigners = new Set<{
    owner?: VotingTransactionOwner;
    vendor: DeviceType;
  }>();
  private signedExactPayment?: Readonly<{
    walletId: string;
    signedTransaction: string;
    network: DappNetwork;
    isCollateralPreparation: boolean;
  }>;

  private acquireWalletSendLease = async (
    walletId: string,
    generation = this.transactionGeneration
  ): Promise<boolean> => {
    if (this.walletSendLease) return generation === this.transactionGeneration;
    const lease =
      await this.stores.transactions.acquireWalletSendLock(walletId);
    if (generation !== this.transactionGeneration) {
      lease.release();
      return false;
    }
    this.walletSendLease = lease;
    return true;
  };

  private releaseWalletSendLease = (): void => {
    this.walletSendLease?.release();
    this.walletSendLease = undefined;
  };

  @observable
  isRepairingHardwareWallet = false;

  repairHardwareWallet = async (walletId: string, deviceModel: string) => {
    if (this.isRepairingHardwareWallet)
      throw new Error('Hardware wallet repair is already running');
    const isCurrentWallet = () => {
      const wallet = this.stores.wallets.active;
      return (
        !!wallet &&
        wallet.id === walletId &&
        !wallet.isLegacy &&
        !wallet.hasPassword &&
        !wallet.isHardwareWallet
      );
    };
    if (!isCurrentWallet()) throw new Error('Wallet is unavailable for repair');
    runInAction(() => {
      this.isRepairingHardwareWallet = true;
    });
    try {
      await repairHardwareWalletPairing(
        this.api,
        walletId,
        deviceModel,
        isCurrentWallet
      );
      await this._refreshHardwareWalletsLocalData();
      await this.stores.wallets.refreshWalletsData();
    } finally {
      runInAction(() => {
        this.isRepairingHardwareWallet = false;
      });
    }
  };

  @observable
  selectCoinsRequest: Request<CoinSelectionsResponse> = new Request(
    this.api.ada.selectCoins
  );
  @observable
  sendMoneyRequest: Request<CreateExternalTransactionResponse> = new Request(
    this.api.ada.submitHardwareTransaction
  );
  // @TODO - improve types
  getPublicKeyRequest: Request<any> = new Request(this.api.ada.getPublicKey);
  // @TODO - improve types
  constructAddressRequest: Request<any> = new Request(
    this.api.ada.constructAddress
  );
  @observable
  hardwareWalletsLocalDataRequest: Request<HardwareWalletsLocalData> =
    new Request(this.api.localStorage.getHardwareWalletsLocalData);
  @observable
  setHardwareWalletLocalDataRequest: Request<HardwareWalletLocalData> =
    new Request(this.api.localStorage.setHardwareWalletLocalData);
  @observable
  unsetHardwareWalletLocalDataRequest: Request<void> = new Request(
    this.api.localStorage.unsetHardwareWalletLocalData
  );
  @observable
  hardwareWalletDevicesRequest: Request<HardwareWalletsLocalData> = new Request(
    this.api.localStorage.getHardwareWalletDevices
  );
  @observable
  setHardwareWalletDeviceRequest: Request<HardwareWalletLocalData> =
    new Request(this.api.localStorage.setHardwareWalletDevice);
  @observable
  overrideHardwareWalletDevicesRequest: Request<HardwareWalletDevicesType> =
    new Request(this.api.localStorage.overrideHardwareWalletDevices);
  @observable
  unsetHardwareWalletDeviceRequest: Request<HardwareWalletLocalData> =
    new Request(this.api.localStorage.unsetHardwareWalletDevice);
  @observable
  unsetHardwareWalletDevicesAllRequest: Request<void> = new Request(
    this.api.localStorage.unsetHardwareWalletDevicesAll
  );
  @observable
  unsetHardwareWalletLocalDataAllRequest: Request<HardwareWalletLocalData> =
    new Request(this.api.localStorage.unsetHardwareWalletLocalDataAll);
  @observable
  hwDeviceStatus: HwDeviceStatus = HwDeviceStatuses.CONNECTING;
  @observable
  extendedPublicKey:
    | HardwareWalletExtendedPublicKeyResponse
    | null
    | undefined = null;
  @observable
  // @ts-ignore ts-migrate(2741) FIXME: Property 'coinSelection' is missing in type '{}' b... Remove this comment to see the full error message
  txSignRequest: TxSignRequestTypes = {};
  @observable
  transportDevice: TransportDevice | null | undefined = null;
  @observable
  signedTx: string | null | undefined = null;
  @observable
  isTransactionPending = false;
  @observable
  isTrezorBridgeInstalled = false;
  @observable
  isTransactionInitiated = false;
  @observable
  activeDevicePath: string | null | undefined = null;
  @observable
  unfinishedWalletTxSigning: string | null | undefined = null;
  @observable
  isListeningForDevice = false;
  @observable
  isConnectInitiated = false;
  @observable
  isAddressVerificationInitiated = false;
  @observable
  isWalletPairingInitiated = false;
  private pairingGeneration = 0;
  private creatingPairingGeneration: number | null = null;
  @observable
  unfinishedWalletAddressVerification: WalletAddress | null | undefined = null;
  @observable
  isAddressDerived = false;
  @observable
  isAddressChecked = false;
  @observable
  isAddressCorrect: boolean | null | undefined = null;
  @observable.ref
  // @ts-ignore ts-migrate(2739) FIXME: Type '{}' is missing the following properties from... Remove this comment to see the full error message
  tempAddressToVerify: TempAddressToVerify = {};
  @observable
  isExportKeyAborted = false;
  @observable
  activeDelegationWalletId: string | null | undefined = null;
  @observable
  activeVotingWalletId: string | null | undefined = null;
  @observable
  votingData: VotingDataType | null | undefined = null;
  cardanoAdaAppPoller: CardanoAdaAppPoller | null;
  // @ts-ignore ts-migrate(2304) FIXME: Cannot find name 'IntervalID'.
  checkTransactionTimeInterval: IntervalID | null | undefined = null;
  @observable.shallow
  connectedHardwareWalletsDevices: Map<
    string,
    LedgerDevicePayload | TrezorDevicePayload
  > = new Map();
  private readonly ledgerAppVersions = new Map<string, string>();
  private readonly trezorConnectionGenerations = new Map<string, number>();

  getConnectedHardwareWalletDevice = (
    device: Partial<TransportDevice>,
    alternatePath?: string | null
  ): LedgerDevicePayload | TrezorDevicePayload | undefined => {
    const matches = (live: LedgerDevicePayload | TrezorDevicePayload) =>
      live &&
      !live.disconnected &&
      live.deviceType === device.deviceType &&
      (device.deviceType === DeviceTypes.LEDGER ||
        live.deviceModel === device.deviceModel) &&
      (device.deviceType !== DeviceTypes.TREZOR ||
        !device.deviceId ||
        !live.deviceId ||
        live.deviceId === device.deviceId);
    for (const path of [device.path, alternatePath]) {
      const live = path && this.connectedHardwareWalletsDevices.get(path);
      if (live && matches(live)) return live;
    }
    if (device.deviceType === DeviceTypes.TREZOR && device.deviceId) {
      const candidates = [
        ...this.connectedHardwareWalletsDevices.values(),
      ].filter((live) => matches(live) && live.deviceId === device.deviceId);
      if (candidates.length === 1) return candidates[0];
    }
    return undefined;
  };

  isHardwareWalletConnected = (walletId: string): boolean => {
    const pairing = this.hardwareWalletsConnectionData?.[walletId];
    return !!(
      pairing &&
      this.getConnectedHardwareWalletDevice(pairing.device, pairing.path)
    );
  };

  setup() {
    // @ts-ignore ts-migrate(2554) FIXME: Expected 2 arguments, but got 1.
    logger.debug('[HW-DEBUG] HWStore - setup');
    const { hardwareWallets: hardwareWalletsActions } = this.actions;
    hardwareWalletsActions.sendMoney.listen(this._sendMoney);
    hardwareWalletsActions.refreshHardwareWalletsLocalData.listen(
      this._refreshHardwareWalletsLocalData
    );
    getHardwareWalletConnectionChannel.onReceive(
      // @ts-ignore ts-migrate(2345) FIXME: Argument of type '(params: HardwareWalletConnectio... Remove this comment to see the full error message
      this._changeHardwareWalletConnectionStatus
    );
    this.initTrezor();
    this.initLedger();
    this.hardwareWalletsLocalDataRequest.execute();
    this.hardwareWalletDevicesRequest.execute();
  }

  initTrezor = async () => {
    if (isHardwareWalletSupportEnabled && isTrezorEnabled) {
      // @ts-ignore ts-migrate(2554) FIXME: Expected 2 arguments, but got 1.
      logger.debug('[HW-DEBUG] HWStore - start trezor');
      await handleInitTrezorConnectChannel.request();
      await this.getAvailableDevices({
        isTrezor: true,
      });
    }
  };
  initLedger = async () => {
    // @ts-ignore ts-migrate(2554) FIXME: Expected 2 arguments, but got 1.
    logger.debug(
      `[HW-DEBUG] HWStore - initLedger() | isHardwareWalletSupportEnabled=${isHardwareWalletSupportEnabled.toString()} isLedgerEnabled=${isLedgerEnabled.toString()}`
    );

    if (isHardwareWalletSupportEnabled && isLedgerEnabled) {
      // @ts-ignore ts-migrate(2554) FIXME: Expected 2 arguments, but got 1.
      logger.debug('[HW-DEBUG] HWStore - start ledger');
      // @ts-ignore ts-migrate(1320) FIXME: Type of 'await' operand must either be a valid pro... Remove this comment to see the full error message
      await this.hardwareWalletDevicesRequest.execute();
      const storedDevices = this.hardwareWalletDevicesRequest.result;
      // @ts-ignore ts-migrate(2554) FIXME: Expected 2 arguments, but got 1.
      logger.debug('[HW-DEBUG] HWStore - storedDevices fetched');
      const devicesWithoutLedgers = {};
      map(storedDevices, async (device) => {
        if (device.deviceType === DeviceTypes.TREZOR) {
          devicesWithoutLedgers[device.id] = device;
        }
      });
      // @ts-ignore ts-migrate(2554) FIXME: Expected 2 arguments, but got 1.
      logger.debug('[HW-DEBUG] HWStore - Remove all LEDGERS from LC');
      // @ts-ignore ts-migrate(1320) FIXME: Type of 'await' operand must either be a valid pro... Remove this comment to see the full error message
      await this.overrideHardwareWalletDevicesRequest.execute(
        devicesWithoutLedgers
      );
      // @ts-ignore ts-migrate(2554) FIXME: Expected 2 arguments, but got 1.
      logger.debug('[HW-DEBUG] HWStore - Refresh LC');
      await this._refreshHardwareWalletsLocalData();
      await this._refreshHardwareWalletDevices();
      // @ts-ignore ts-migrate(2554) FIXME: Expected 2 arguments, but got 1.
      logger.debug('[HW-DEBUG] HWStore - INIT Ledger listeners');
      await handleInitLedgerConnectChannel.request();
      await this.getAvailableDevices({
        isTrezor: false,
      });
    }
  };

  waitForLedgerDevicesToConnect = async () => {
    const device = await waitForLedgerDevicesToConnectChannel.request();
    runInAction('HardwareWalletsStore:: register connected Ledger', () => {
      this.ledgerAppVersions.delete(device.path);
      this.connectedHardwareWalletsDevices.set(device.path, device);
    });
    return device;
  };

  getDappTransactionCapability = (
    walletId: string
  ): HardwareTransactionCapability => {
    const connection = find(
      this.hardwareWalletsConnectionData,
      (connectionData) => connectionData.id === walletId
    );
    if (!connection) throw new Error('Hardware wallet is not paired');
    const connector = this.getDappConnectorCapability(walletId);
    return dappHardwareCapability(
      connection.device.deviceType,
      connector?.rowId,
      connector?.physicalCertified
    );
  };
  private getNativeTransactionCapability = (
    walletId: string
  ): HardwareTransactionCapability => {
    const connection = find(
      this.hardwareWalletsConnectionData,
      (connectionData) => connectionData.id === walletId
    );
    if (!connection) throw new Error('Hardware wallet is not paired');
    return dappHardwareCapability(
      connection.device.deviceType,
      `${connection.device.deviceType}-native`,
      true
    );
  };

  refreshDappConnectorCapability = async (
    walletId: string
  ): Promise<HardwareConnectorCapabilityEvidence | undefined> => {
    const current = this.getDappConnectorCapability(walletId);
    const connection = this.hardwareWalletsConnectionData[walletId];
    if (current && current.model === connection.device.deviceModel)
      return current;
    const storedPaths = [connection?.device.path, connection?.path];
    const connectedAtStoredPath = storedPaths
      .map((path) => path && this.connectedHardwareWalletsDevices.get(path))
      .find(
        (device) =>
          device &&
          !device.disconnected &&
          device.deviceType === DeviceTypes.LEDGER
      );
    const matchingLedgers = [
      ...this.connectedHardwareWalletsDevices.values(),
    ].filter(
      (device) =>
        !device.disconnected &&
        device.deviceType === DeviceTypes.LEDGER &&
        connection?.device.deviceType === DeviceTypes.LEDGER
    );
    const connected =
      connectedAtStoredPath ||
      (matchingLedgers.length === 1 ? matchingLedgers[0] : undefined);
    const path = connected?.path;
    if (
      path &&
      connected &&
      !connected.disconnected &&
      connected.deviceType === DeviceTypes.LEDGER &&
      connection.device.deviceType === DeviceTypes.LEDGER
    ) {
      this.ledgerAppVersions.delete(path);
      const version = await getCardanoAdaAppChannel.request({ path });
      if (this.connectedHardwareWalletsDevices.get(path) !== connected)
        return undefined;
      this.ledgerAppVersions.set(
        path,
        `${version.major}.${version.minor}.${version.patch}`
      );
      if (
        connection.device.path !== path ||
        connection.device.deviceModel !== connected.deviceModel
      ) {
        await this._setHardwareWalletLocalData({
          walletId,
          data: {
            device: {
              ...connection.device,
              path,
              deviceModel: connected.deviceModel,
              deviceName: connected.deviceName || connection.device.deviceName,
            },
          },
        });
      }
    }
    return this.getDappConnectorCapability(walletId);
  };

  private refreshNativeTrezorConnection = async (walletId: string) => {
    const connection = this.hardwareWalletsConnectionData[walletId];
    if (connection?.device.deviceType !== DeviceTypes.TREZOR)
      throw new Error('Hardware wallet is not connected');
    const matches = (
      device: LedgerDevicePayload | TrezorDevicePayload | undefined
    ) =>
      device &&
      device.path &&
      !device.disconnected &&
      device.deviceType === DeviceTypes.TREZOR &&
      device.deviceModel === connection.device.deviceModel;
    const storedDevice = [connection.device.path, connection.path]
      .map((path) =>
        path ? this.connectedHardwareWalletsDevices.get(path) : undefined
      )
      .find(matches);
    const candidates = [
      ...this.connectedHardwareWalletsDevices.values(),
    ].filter(matches);
    const connected =
      storedDevice || (candidates.length === 1 ? candidates[0] : undefined);
    const path = connected?.path;
    if (!connected || !path)
      throw new Error('Hardware wallet is not connected');

    const generation = this.trezorConnectionGenerations.get(path);
    const deviceId = connected.deviceId;
    const model = connection.device.deviceModel;
    const publicKeyHex = connection.extendedPublicKey?.publicKeyHex;
    const chainCodeHex = connection.extendedPublicKey?.chainCodeHex;
    const samePairing = () => {
      const current = this.hardwareWalletsConnectionData[walletId];
      return (
        current?.id === connection.id &&
        current.device.deviceType === DeviceTypes.TREZOR &&
        current.device.deviceModel === model &&
        current.extendedPublicKey?.publicKeyHex === publicKeyHex &&
        current.extendedPublicKey?.chainCodeHex === chainCodeHex
      );
    };
    const sameDevice = () => {
      const current = this.connectedHardwareWalletsDevices.get(path);
      return (
        matches(current) &&
        current?.deviceId === deviceId &&
        this.trezorConnectionGenerations.get(path) === generation
      );
    };

    const device = await getHardwareWalletTransportChannel.request({
      devicePath: path,
      isTrezor: true,
    });
    if (
      !samePairing() ||
      !sameDevice() ||
      device.path !== path ||
      device.deviceType !== DeviceTypes.TREZOR ||
      device.deviceModel !== model ||
      (deviceId && device.deviceId !== deviceId)
    )
      throw new Error('Hardware wallet connection changed');

    await this._setHardwareWalletLocalData({
      walletId,
      data: {
        device: {
          ...this.hardwareWalletsConnectionData[walletId].device,
          ...device,
        },
      },
    });
    if (!samePairing() || !sameDevice())
      throw new Error('Hardware wallet connection changed');
  };

  getDappConnectorCapability = (
    walletId: string
  ): HardwareConnectorCapabilityEvidence | undefined => {
    const connection = find(
      this.hardwareWalletsConnectionData,
      (connectionData) => connectionData.id === walletId
    );
    const connected =
      connection &&
      this.getConnectedHardwareWalletDevice(connection.device, connection.path);
    const path = connected?.path;
    if (
      !connection ||
      !path ||
      !connected ||
      connected.disconnected ||
      connected.deviceType !== connection.device.deviceType
    )
      return undefined;
    const model = connected.deviceModel;
    const version =
      connection.device.deviceType === DeviceTypes.LEDGER
        ? this.ledgerAppVersions.get(path)
        : connection.device.firmwareVersion;
    if (
      !model ||
      !version ||
      (connection.device.deviceType === DeviceTypes.LEDGER &&
        ![
          DeviceModels.LEDGER_NANO_S,
          DeviceModels.LEDGER_NANO_S_PLUS,
          DeviceModels.LEDGER_NANO_X,
          DeviceModels.LEDGER_FLEX,
        ].includes(model as LedgerModel)) ||
      (connection.device.deviceType === DeviceTypes.TREZOR &&
        ![DeviceModels.TREZOR_ONE, DeviceModels.TREZOR_T].includes(
          model as TrezorModel
        ))
    )
      return undefined;
    return dappHardwareConnectorCapability(
      connection.device.deviceType,
      model,
      version
    );
  };

  getDappAccountPublicKey = (
    walletId: string,
    activation: HardwareConnectorActivation
  ): string => {
    const current = this.getDappConnectorCapability(walletId);
    if (
      !current ||
      !activation.packagedEnabled ||
      !activation.physicalCertified ||
      current.matrixRevision !== activation.matrixRevision ||
      current.rowId !== activation.rowId ||
      current.vendor !== activation.vendor ||
      current.model !== activation.model ||
      current.appVersion !== activation.appVersion ||
      current.firmwareVersion !== activation.firmwareVersion ||
      current.physicalCertified !== activation.physicalCertified ||
      current.certifiedExtensions.join(',') !==
        activation.certifiedExtensions.join(',') ||
      !activation.certifiedExtensions.includes(104)
    )
      throw new Error('Hardware connector capability changed');
    const connection = find(
      this.hardwareWalletsConnectionData,
      (connectionData) => connectionData.id === walletId
    );
    const publicKeyHex = connection?.extendedPublicKey.publicKeyHex;
    const chainCodeHex = connection?.extendedPublicKey.chainCodeHex;
    if (
      !/^[0-9a-fA-F]{64}$/.test(publicKeyHex || '') ||
      !/^[0-9a-fA-F]{64}$/.test(chainCodeHex || '')
    )
      throw new Error('Invalid hardware account public key');
    return bech32EncodePublicKey(
      Buffer.from(`${publicKeyHex}${chainCodeHex}`, 'hex')
    );
  };

  signDappData = async (
    walletId: string,
    message: HardwareMessageRequest,
    activation: HardwareConnectorActivation
  ) => {
    if (!global.cip30Enabled)
      throw new Error('Exact hardware transaction is unavailable');
    const current = this.getDappConnectorCapability(walletId);
    if (
      !current ||
      !activation.packagedEnabled ||
      !activation.physicalCertified ||
      current.matrixRevision !== activation.matrixRevision ||
      current.rowId !== activation.rowId ||
      current.vendor !== activation.vendor ||
      current.model !== activation.model ||
      current.appVersion !== activation.appVersion ||
      current.firmwareVersion !== activation.firmwareVersion ||
      current.physicalCertified !== activation.physicalCertified ||
      current.certifiedExtensions.join(',') !==
        activation.certifiedExtensions.join(',')
    )
      throw new Error('Hardware connector capability changed');
    const connection = find(
      this.hardwareWalletsConnectionData,
      (connectionData) => connectionData.id === walletId
    );
    const connected =
      connection &&
      this.getConnectedHardwareWalletDevice(connection.device, connection.path);
    const path = connected?.path;
    if (
      !connection ||
      !path ||
      !connected ||
      connected.disconnected ||
      connected.deviceType !== activation.vendor
    )
      throw new Error('Hardware wallet is not connected');
    return signExactHardwareMessageChannel.request({
      vendor: activation.vendor,
      ...(activation.vendor === DeviceTypes.LEDGER ? { ledgerPath: path } : {}),
      capability: activation,
      message,
    });
  };

  signDappTransaction = async (
    walletId: string,
    preparation: HardwareTransactionPreparation
  ): Promise<string> => {
    if (!global.cip30Enabled)
      throw new Error('Exact hardware transaction is unavailable');
    if (preparation.status === 'empty') return 'a0';
    return (await this.signExactTransaction(walletId, preparation))
      .witnessSetCbor;
  };

  private signExactTransaction = async (
    walletId: string,
    preparation: HardwareTransactionPreparation,
    owner?: VotingTransactionOwner
  ) => {
    if (!global.cip30Enabled)
      throw new Error('Exact hardware transaction is unavailable');
    if (
      preparation.status !== 'ready' ||
      !preparation.exact.capability.physicalCertified ||
      !preparation.exact.capability.productEnabled
    )
      throw new Error('Hardware exact transaction is not enabled');

    if (
      preparation.exact.capability.vendor === DeviceTypes.LEDGER &&
      preparation.exact.capability.rowId === 'ledger-native'
    )
      await this.refreshDappConnectorCapability(walletId);

    if (
      preparation.exact.capability.vendor === DeviceTypes.TREZOR &&
      preparation.exact.capability.rowId === 'trezor-native'
    )
      await this.refreshNativeTrezorConnection(walletId);

    const connection = find(
      this.hardwareWalletsConnectionData,
      (connectionData) => connectionData.id === walletId
    );
    const connected =
      connection &&
      this.getConnectedHardwareWalletDevice(connection.device, connection.path);
    const path = connected?.path;
    if (
      !connection ||
      !path ||
      !connected ||
      connected.disconnected ||
      connected.deviceType !== connection.device.deviceType ||
      preparation.exact.capability.vendor !== connection.device.deviceType
    )
      throw new Error('Hardware wallet is not connected');

    const signer = { owner, vendor: connection.device.deviceType };
    this.exactSigners.add(signer);
    try {
      traceHardwareTransaction(logger, 'requesting device signature over IPC', {
        vendor: signer.vendor,
        capabilityRow: preparation.exact.capability.rowId,
      });
      const result = await signExactHardwareTransactionChannel.request({
        walletId,
        vendor: connection.device.deviceType,
        ...(connection.device.deviceType === DeviceTypes.LEDGER
          ? { ledgerPath: path }
          : {}),
        exact: preparation.exact,
      });
      traceHardwareTransaction(logger, 'signed transaction received over IPC', {
        vendor: signer.vendor,
        witnessSetBytes: result.witnessSetCbor.length / 2,
        transactionBytes: result.signedTransactionCbor.length / 2,
      });
      return result;
    } catch (error) {
      traceHardwareTransaction(logger, 'device signature IPC failed', {
        vendor: signer.vendor,
        ...hardwareTransactionError(error),
      });
      throw error;
    } finally {
      this.exactSigners.delete(signer);
    }
  };

  useCardanoAppInterval = (
    devicePath: string | null | undefined,
    txWalletId: string | null | undefined,
    verificationAddress?: WalletAddress | null | undefined
  ) => {
    this.cardanoAdaAppPoller?.stop();

    const poller = () => {
      let canRun = true;
      let isRunning = false;

      const connectedDevice =
        this.connectedHardwareWalletsDevices.get(devicePath);

      const product =
        connectedDevice?.deviceType === 'ledger'
          ? connectedDevice?.product
          : null;

      const run = async () => {
        try {
          if (!canRun) {
            return;
          }

          isRunning = true;

          await this.getCardanoAdaApp({
            path: devicePath,
            walletId: txWalletId,
            address: verificationAddress,
            product,
          });
        } catch (_error) {
          if (!canRun) {
            return;
          }

          isRunning = false;

          setTimeout(run, CARDANO_ADA_APP_POLLING_INTERVAL);
        }
      };

      run();

      return {
        stop: () => {
          canRun = false;
          isRunning = false;
        },
        isRunning: () => isRunning,
      };
    };

    this.cardanoAdaAppPoller = poller();
  };

  getAvailableDevices = async (params: { isTrezor: boolean }) => {
    const { isTrezor } = params;
    // @ts-ignore ts-migrate(1320) FIXME: Type of 'await' operand must either be a valid pro... Remove this comment to see the full error message
    await this.hardwareWalletsLocalDataRequest.execute();
    // @ts-ignore ts-migrate(1320) FIXME: Type of 'await' operand must either be a valid pro... Remove this comment to see the full error message
    await this.hardwareWalletDevicesRequest.execute();
    // @ts-ignore ts-migrate(2554) FIXME: Expected 2 arguments, but got 1.
    logger.debug('[HW-DEBUG] HWStore - getAvailableDevices');
    // Initiate Device Check for each stored device
    map(this.hardwareWalletDevices, async (device) => {
      // Prevent device check if device is TREZOR and bridge not installed
      if (
        (!isTrezor && device.deviceType !== DeviceTypes.LEDGER) ||
        (isTrezor &&
          (device.deviceType !== DeviceTypes.TREZOR ||
            (device.deviceType === DeviceTypes.TREZOR &&
              !this.isTrezorBridgeInstalled)))
      ) {
        return;
      }

      try {
        // @ts-ignore ts-migrate(2554) FIXME: Expected 2 arguments, but got 1.
        logger.debug('[HW-DEBUG] HWStore - CHECK device');

        if (device.deviceType === DeviceTypes.TREZOR) {
          await getHardwareWalletTransportChannel.request({
            // @ts-ignore ts-migrate(2339) FIXME: Property 'path' does not exist on type 'HardwareWa... Remove this comment to see the full error message
            devicePath: device.path,
            isTrezor: true,
          });
        }
      } catch (e) {
        // @ts-ignore ts-migrate(2554) FIXME: Expected 2 arguments, but got 1.
        // eslint-disable-next-line
        logger.debug(' HWStore - CHECK device Error');
      }
    });
    await this._refreshHardwareWalletsLocalData();
    await this._refreshHardwareWalletDevices();
  };
  private prepareExactPayment = async (
    walletId: string,
    constructionData: ConstructTransactionData['data']
  ): Promise<PreparedExactPayment> => {
    if (!global.cip30Enabled || !constructionData)
      throw new Error('Exact hardware transaction is unavailable');
    const { transaction: unsignedTransaction, coinSelection } =
      await this.api.ada.constructTransaction({
        walletId,
        data: constructionData,
      });
    const network = Object.freeze(this.dappNetwork());
    const snapshot = reconcileTransactionContext(
      await this.api.ada.getDappTransactionContext({
        walletId,
        request: {
          revision: 1,
          network,
          transactions: [unsignedTransaction],
        },
      }),
      {
        walletId,
        network: {
          networkId: network.network_id,
          networkMagic: network.network_magic,
          genesisHash: network.genesis_hash,
        },
        transactions: [unsignedTransaction],
      }
    );
    let preparation = prepareHardwareTransaction(
      snapshot,
      0,
      false,
      this.getNativeTransactionCapability(walletId)
    );
    if (preparation.status !== 'ready')
      throw new Error('Hardware exact transaction is not enabled');
    if (preparation.exact.capability.vendor === DeviceTypes.LEDGER) {
      const connection = get(this.hardwareWalletsConnectionData, walletId);
      const key = connection?.extendedPublicKey;
      const exact = await bindPaymentChange(
        preparation.exact,
        coinSelection.outputs,
        `${key?.publicKeyHex}${key?.chainCodeHex}`
      );
      preparation = { ...preparation, exact };
    }
    return Object.freeze({
      unsignedTransaction,
      coinSelection: Object.freeze(coinSelection),
      network,
      snapshot,
      preparation: Object.freeze(preparation),
    });
  };

  private signExactPayment = async (walletId: string) => {
    const generation = this.transactionGeneration;
    const exactPayment = this.txSignRequest.exactPayment;
    if (!global.cip30Enabled || !exactPayment?.constructionData)
      throw new Error('Exact hardware transaction is unavailable');
    const constructionData = cloneDeep(exactPayment.constructionData);
    const isCollateralPreparation = exactPayment.isCollateralPreparation;
    if (
      isCollateralPreparation &&
      this.stores.collateral.preparation?.walletId !== walletId
    )
      throw new Error('Collateral preparation does not match wallet');
    if (!(await this.acquireWalletSendLease(walletId, generation))) return;
    const prepared = await this.prepareExactPayment(walletId, constructionData);
    if (generation !== this.transactionGeneration) return;
    const { preparation, network } = prepared;
    runInAction('HardwareWalletsStore:: verify exact transaction', () => {
      this.hwDeviceStatus = HwDeviceStatuses.VERIFYING_TRANSACTION;
    });
    const { signedTransactionCbor: signedTransaction } =
      await this.signExactTransaction(
        walletId,
        preparation,
        this.votingTransactionOwner
      );
    if (generation !== this.transactionGeneration) return;
    this.signedExactPayment = Object.freeze({
      walletId,
      signedTransaction,
      network,
      isCollateralPreparation,
    });
    runInAction('HardwareWalletsStore:: exact transaction verified', () => {
      this.txSignRequest = {
        ...this.txSignRequest,
        coinSelection: prepared.coinSelection,
        exactPayment: {
          ...exactPayment,
          constructionData,
          isCollateralPreparation,
          unsignedTransaction: prepared.unsignedTransaction,
          signedTransaction,
        },
      };
      this.signedTx = signedTransaction;
      this.hwDeviceStatus = HwDeviceStatuses.VERIFYING_TRANSACTION_SUCCEEDED;
    });
  };

  private submitExactPayment = async (
    walletId: string,
    signedTransaction: string,
    network: DappNetwork,
    isCollateralPreparation: boolean
  ): Promise<NativeApprovalResult> => {
    if (!global.cip30Enabled)
      throw new Error('Exact hardware transaction is unavailable');
    if (!signedTransaction)
      throw new Error('Exact hardware transaction is not signed');
    const submission = await this.api.ada.submitDappTransaction({
      walletId,
      request: {
        revision: 1,
        network,
        transaction: signedTransaction,
      },
    });
    if (submission.status === 'rejected' || submission.status === 'expired')
      return Object.freeze({
        status: 'rejected' as const,
        errorCode: submission.status,
      });
    if (submission.status !== 'submitted' && submission.status !== 'in_ledger')
      return Object.freeze({
        status: 'submission-unknown' as const,
        transactionIds: Object.freeze([submission.transaction_id]),
      });
    if (isCollateralPreparation)
      await this.stores.collateral.trackPreparation(
        walletId,
        submission.transaction_id
      );
    return Object.freeze({
      status: 'submitted' as const,
      transactionIds: Object.freeze([submission.transaction_id]),
    });
  };
  @action
  setTransactionPendingState = (isTransactionPending: boolean) => {
    runInAction('HardwareWalletsStore:: set transaction state', () => {
      this.isTransactionPending = isTransactionPending;
    });
  };

  submitConstructedNativeTransaction = async ({
    walletId,
    data,
    action: nativeAction,
  }: {
    walletId: string;
    data: ConstructTransactionData['data'];
    action: NativeTransactionAction;
  }): Promise<{ id: string }> => {
    if (!global.cip30Enabled)
      throw new Error('Exact hardware transaction is unavailable');
    const wallet = this.stores.wallets.getWalletById(walletId);
    if (!wallet)
      throw new Error('Wallet required before preparing transaction');
    let hardwarePreparation: HardwareTransactionPreparation | undefined;
    const result = await this.stores.walletApproval.nativeTransactions.run({
      walletId,
      ownerSignal: new AbortController().signal,
      prepare: async () => {
        const constructed = await this.api.ada.constructTransaction({
          walletId,
          data,
        });
        const network = this.dappNetwork();
        const rawContext = await this.api.ada.getDappTransactionContext({
          walletId,
          request: {
            revision: 1,
            network,
            transactions: [constructed.transaction],
          },
        });
        const snapshot = reconcileTransactionContext(rawContext, {
          walletId,
          network: {
            networkId: network.network_id,
            networkMagic: network.network_magic,
            genesisHash: network.genesis_hash,
          },
          transactions: [constructed.transaction],
        });
        let preparation = prepareHardwareTransaction(
          snapshot,
          0,
          false,
          this.getNativeTransactionCapability(walletId)
        );
        if (preparation.status !== 'ready')
          throw new Error('Hardware exact transaction is not enabled');
        if (preparation.exact.capability.vendor === DeviceTypes.LEDGER) {
          const connection = get(this.hardwareWalletsConnectionData, walletId);
          const key = connection?.extendedPublicKey;
          const exact = await bindPaymentChange(
            preparation.exact,
            constructed.coinSelection.outputs,
            `${key?.publicKeyHex}${key?.chainCodeHex}`
          );
          preparation = { ...preparation, exact };
        }
        hardwarePreparation = preparation;
        return Object.freeze({
          walletId,
          network: {
            networkId: network.network_id,
            networkMagic: network.network_magic,
            genesisHash: network.genesis_hash,
          },
          action: nativeAction,
          authorization: preparation.exact.capability.vendor,
          items: Object.freeze([
            Object.freeze({
              kind: 'exact-cbor' as const,
              cbor: constructed.transaction,
              transactionContext: snapshot,
              selectionFacts: Object.freeze({
                deposits: constructed.coinSelection.deposits
                  .times(LOVELACES_PER_ADA)
                  .toFixed(0),
                refunds: constructed.coinSelection.depositsReclaimed
                  .times(LOVELACES_PER_ADA)
                  .toFixed(0),
              }),
            }),
          ]),
          context: Object.freeze({
            walletName: wallet.name,
            networkName: global.environment.network,
          }),
        });
      },
      execute: async (_prepared, _passphrase, signal, markSubmitting) => {
        if (!hardwarePreparation)
          return Object.freeze({
            status: 'rejected' as const,
            errorCode: 'transaction_plan_changed',
          });
        const signed = await this.signExactTransaction(
          walletId,
          hardwarePreparation
        );
        if (signal.aborted)
          return Object.freeze({
            status: 'rejected' as const,
            errorCode: 'cancelled',
          });
        traceHardwareTransaction(
          logger,
          'authorizing native transaction submission',
          {}
        );
        await markSubmitting();
        const network = this.dappNetwork();
        traceHardwareTransaction(
          logger,
          'submitting signed native transaction',
          {
            transactionBytes: signed.signedTransactionCbor.length / 2,
          }
        );
        const submission = await this.api.ada
          .submitDappTransaction({
            walletId,
            request: {
              revision: 1,
              network,
              transaction: signed.signedTransactionCbor,
            },
          })
          .catch((error) => {
            traceHardwareTransaction(
              logger,
              'native transaction submission failed',
              {
                ...hardwareTransactionError(error),
              }
            );
            throw error;
          });
        traceHardwareTransaction(
          logger,
          'native transaction submission response',
          {
            status: submission.status,
          }
        );
        if (submission.status === 'rejected' || submission.status === 'expired')
          return Object.freeze({
            status: 'rejected' as const,
            errorCode: submission.status,
          });
        if (
          submission.status !== 'submitted' &&
          submission.status !== 'in_ledger'
        )
          return Object.freeze({
            status: 'submission-unknown' as const,
            transactionIds: Object.freeze([submission.transaction_id]),
          });
        return Object.freeze({
          status: 'submitted' as const,
          transactionIds: Object.freeze([submission.transaction_id]),
        });
      },
    });
    if (result.status !== 'submitted')
      throw new Error(
        'errorCode' in result
          ? result.errorCode
          : 'Transaction was not submitted'
      );
    return { id: result.transactionIds[0] };
  };
  _sendMoney = async (params?: {
    isDelegationTransaction?: boolean;
    isVotingRegistrationTransaction?: boolean;
    selectedWalletId?: string;
  }) => {
    const isDelegationTransaction = get(params, 'isDelegationTransaction');
    const isVotingRegistrationTransaction = get(
      params,
      'isVotingRegistrationTransaction'
    );
    const activeWalletId = get(this.stores.wallets, ['active', 'id']);
    const selectedWalletId = get(params, 'selectedWalletId');
    const walletId = selectedWalletId || activeWalletId;

    if (!walletId) {
      throw new Error('Active wallet required before sending.');
    }
    let transaction: CreateExternalTransactionResponse;
    const exactPayment = this.txSignRequest.exactPayment;
    const initiatedPayment = this.signedExactPayment;
    if (initiatedPayment) {
      if (initiatedPayment.walletId !== walletId || !this.walletSendLease)
        throw new Error('Exact hardware transaction is unavailable');
      const lease = this.walletSendLease;
      this.walletSendLease = undefined;
      this.signedExactPayment = undefined;
      let result: NativeApprovalResult;
      try {
        result = await this.submitExactPayment(
          walletId,
          initiatedPayment.signedTransaction,
          initiatedPayment.network,
          initiatedPayment.isCollateralPreparation
        );
      } finally {
        lease.release();
      }
      if (result.status !== 'submitted') {
        this.setTransactionPendingState(false);
        return;
      }
      transaction = { id: result.transactionIds[0] };
    } else if (
      exactPayment &&
      !isDelegationTransaction &&
      !isVotingRegistrationTransaction
    ) {
      if (!global.cip30Enabled || !exactPayment.constructionData)
        throw new Error('Exact hardware transaction is unavailable');
      const owner = new AbortController();
      this.nativePaymentOwner = owner;
      let authoritativePayment: PreparedExactPayment | undefined;
      const constructionData = cloneDeep(exactPayment.constructionData);
      const isCollateralPreparation = exactPayment.isCollateralPreparation;
      if (
        isCollateralPreparation &&
        this.stores.collateral.preparation?.walletId !== walletId
      )
        throw new Error('Collateral preparation does not match wallet');
      const result = await this.stores.walletApproval.nativeTransactions.run({
        walletId,
        ownerSignal: owner.signal,
        payment: exactPayment.payment,
        prepare: async () => {
          const prepared = await this.prepareExactPayment(
            walletId,
            constructionData
          );
          authoritativePayment = prepared;
          const { network } = prepared;
          return Object.freeze({
            walletId,
            network: Object.freeze({
              networkId: network.network_id,
              networkMagic: network.network_magic,
              genesisHash: network.genesis_hash,
            }),
            action: isCollateralPreparation
              ? ('collateral-preparation' as const)
              : ('payment' as const),
            authorization: prepared.preparation.exact.capability.vendor,
            items: Object.freeze([
              Object.freeze({
                kind: 'exact-cbor' as const,
                cbor: prepared.unsignedTransaction,
                transactionContext: prepared.snapshot,
                selectionFacts: Object.freeze({
                  deposits: prepared.coinSelection.deposits
                    .times(LOVELACES_PER_ADA)
                    .toFixed(0),
                  refunds: prepared.coinSelection.depositsReclaimed
                    .times(LOVELACES_PER_ADA)
                    .toFixed(0),
                }),
              }),
            ]),
            context: Object.freeze({
              walletName:
                this.stores.wallets.getWalletById(walletId)?.name || walletId,
              networkName: global.environment.network,
            }),
          });
        },
        execute: async (_prepared, _passphrase, signal, markSubmitting) => {
          if (!authoritativePayment)
            return Object.freeze({
              status: 'rejected' as const,
              errorCode: 'transaction_plan_changed',
            });
          this.setTransactionPendingState(true);
          const signed = await this.signExactTransaction(
            walletId,
            authoritativePayment.preparation
          );
          if (signal.aborted)
            return Object.freeze({
              status: 'rejected' as const,
              errorCode: 'cancelled',
            });
          await markSubmitting();
          return this.submitExactPayment(
            walletId,
            signed.signedTransactionCbor,
            authoritativePayment.network,
            isCollateralPreparation
          );
        },
      });
      if (this.nativePaymentOwner === owner)
        this.nativePaymentOwner = undefined;
      if (result.status !== 'submitted') {
        this.setTransactionPendingState(false);
        return;
      }
      transaction = { id: result.transactionIds[0] };
    } else {
      const generation = this.transactionGeneration;
      if (
        !this.walletSendLease &&
        !(await this.acquireWalletSendLease(walletId, generation))
      )
        return;
      const lease = this.walletSendLease;
      this.walletSendLease = undefined;
      this.setTransactionPendingState(true);
      try {
        transaction = await (this.sendMoneyRequest.execute({
          walletId,
          signedTransaction: this.signedTx,
        }) as unknown as Promise<CreateExternalTransactionResponse>);
      } catch (error) {
        this.setTransactionPendingState(false);
        throw error;
      } finally {
        lease?.release();
      }
    }

    try {
      if (!isDelegationTransaction) {
        this.checkTransactionTimeInterval = setInterval(
          this.checkTransaction,
          1000,
          {
            transactionId: transaction.id,
            walletId,
            isVotingRegistrationTransaction,
          }
        );
        this.analytics.sendEvent(
          EventCategories.WALLETS,
          'Transaction made',
          'Hardware wallet'
        );
      } else {
        this.setTransactionPendingState(false);
      }
      this.stores.wallets.refreshWalletsData();
      this.sendMoneyRequest.reset();
      return transaction;
    } catch (e) {
      this.setTransactionPendingState(false);
      throw e;
    }
  };
  // Check stake pool transaction state and reset pending state when transaction is "in_ledger"
  @action
  checkTransaction = (request: {
    transactionId: string;
    walletId: string;
    isVotingRegistrationTransaction: boolean;
  }) => {
    const { transactionId, walletId, isVotingRegistrationTransaction } =
      request;

    const recentTransactionsResponse =
      this.stores.transactions._getTransactionsRecentRequest(walletId).result;

    const recentTransactions = recentTransactionsResponse
      ? recentTransactionsResponse.transactions
      : [];
    let targetTransaction;

    if (isVotingRegistrationTransaction) {
      // Return transaction when state is not "PENDING"
      targetTransaction = find(
        recentTransactions,
        (transaction) => transaction.id === transactionId
      );

      if (targetTransaction) {
        // Reset Poller
        if (this.checkTransactionTimeInterval) {
          clearInterval(this.checkTransactionTimeInterval);
          this.checkTransactionTimeInterval = null;
        }

        // Reset pending transaction
        this.setTransactionPendingState(false);

        // Start voting poller and go to the next step
        this.stores.voting._startTransactionPolling();

        this.stores.voting._nextRegistrationStep();
      }
    } else {
      // Return transaction when state is not "PENDING"
      targetTransaction = find(
        recentTransactions,
        (transaction) =>
          transaction.id === transactionId &&
          transaction.state === TransactionStates.OK
      );

      if (targetTransaction) {
        this.resetStakePoolTransactionChecker(walletId);
      }
    }
  };
  @action
  resetStakePoolTransactionChecker = (walletId: string) => {
    if (this.checkTransactionTimeInterval) {
      clearInterval(this.checkTransactionTimeInterval);
      this.checkTransactionTimeInterval = null;
    }

    this.stores.wallets.refreshWalletsData();
    this.isTransactionPending = false;
    // @ts-ignore ts-migrate(2554) FIXME: Expected 1 arguments, but got 0.
    this.actions.dialogs.closeActiveDialog.trigger();
  };

  private dappNetwork = (): DappNetwork => {
    const genesisHash = this.stores.networkStatus.genesisBlockHash;
    if (!genesisHash || !/^[0-9a-f]{64}$/u.test(genesisHash))
      throw new Error('Network genesis hash is unavailable');
    return {
      network_id: hardwareWalletsNetworkConfig.networkId,
      network_magic: hardwareWalletsNetworkConfig.protocolMagic,
      genesis_hash: genesisHash,
    };
  };

  selectCoins = async (
    params: CoinSelectionsPaymentRequestType
  ): Promise<CoinSelectionsResponse> => {
    const { walletId, address, amount, assets, metadata } = params;
    const wallet = this.stores.wallets.getWalletById(walletId);
    if (!wallet)
      throw new Error('Active wallet required before coins selections.');
    if (!global.cip30Enabled) {
      const { amount: totalAmount, availableAmount, reward } = wallet;
      const paymentRequest = Object.freeze({
        ...params,
        ...(assets ? { assets: assets.map((asset) => ({ ...asset })) } : {}),
      });
      this.selectCoinsRequest.reset();
      const coinSelection = await (this.selectCoinsRequest.execute({
        walletId,
        walletBalance: totalAmount,
        availableBalance: availableAmount.plus(reward),
        rewardsBalance: reward,
        payments: { address, amount, assets: paymentRequest.assets },
        metadata,
      }) as unknown as Promise<CoinSelectionsResponse>);
      return { ...coinSelection, paymentRequest };
    }

    try {
      const constructionData: ConstructTransactionData['data'] = {
        encoding: 'base16',
        payments: [
          {
            address,
            amount: { quantity: amount, unit: WalletUnits.LOVELACE },
            ...(assets ? { assets: cloneDeep(assets) } : {}),
          },
        ],
        withdrawal: TransactionWithdrawal,
        metadata: metadata ? cloneDeep(metadata) : null,
      };
      const { transaction, coinSelection } =
        await this.api.ada.constructTransaction({
          walletId,
          data: constructionData,
        });
      return {
        ...coinSelection,
        unsignedTransaction: transaction,
        constructionData,
      };
    } catch (e) {
      runInAction(
        'HardwareWalletsStore:: set Transaction verifying failed',
        () => {
          this.hwDeviceStatus = HwDeviceStatuses.VERIFYING_TRANSACTION_FAILED;
        }
      );
      throw e;
    }
  };

  updateTxSignRequest = (
    coinSelection: CoinSelectionsResponse,
    isCollateralPreparation = false,
    payment?: Readonly<{ address: string; amount: string }>
  ) => {
    this.votingTransactionOwner?.cancel();
    this.setTxSignRequest(coinSelection, isCollateralPreparation, payment);
  };

  private setTxSignRequest = (
    coinSelection: CoinSelectionsResponse,
    isCollateralPreparation = false,
    payment?: Readonly<{ address: string; amount: string }>
  ) => {
    if (!global.cip30Enabled) {
      runInAction('HardwareWalletsStore:: set payment request', () => {
        this.txSignRequest = {
          coinSelection,
          paymentRequest: coinSelection.paymentRequest,
        };
      });
      return;
    }
    runInAction('HardwareWalletsStore:: set exact payment request', () => {
      if (!coinSelection.unsignedTransaction || !coinSelection.constructionData)
        throw new Error('Exact hardware transaction is unavailable');
      this.txSignRequest = {
        coinSelection,
        exactPayment: {
          unsignedTransaction: coinSelection.unsignedTransaction,
          constructionData: cloneDeep(coinSelection.constructionData),
          isCollateralPreparation,
          ...(payment ? { payment } : {}),
        },
      };
    });
  };

  selectDelegationCoins = async (
    params: CoinSelectionsDelegationRequestType
  ) => {
    this.votingTransactionOwner?.cancel();
    const { walletId, poolId, delegationAction } = params;
    const wallet = this.stores.wallets.getWalletById(walletId);
    if (!wallet)
      throw new Error('Active wallet required before coins selections.');
    const generation = this.transactionGeneration;
    if (!(await this.acquireWalletSendLease(walletId, generation)))
      throw new Error('Hardware transaction cancelled');
    const { amount: totalAmount, availableAmount, reward } = wallet;

    try {
      // @ts-ignore ts-migrate(1320) FIXME: Type of 'await' operand must either be a valid pro... Remove this comment to see the full error message
      const coinSelection = await this.selectCoinsRequest.execute({
        walletId,
        walletBalance: totalAmount,
        availableBalance: availableAmount.plus(reward),
        rewardsBalance: reward,
        delegation: {
          poolId,
          delegationAction,
        },
      });
      if (generation !== this.transactionGeneration)
        throw new Error('Hardware transaction cancelled');
      runInAction('HardwareWalletsStore:: set coin selections', () => {
        this.txSignRequest = {
          coinSelection,
        };
      });
      return coinSelection;
    } catch (e) {
      if (generation !== this.transactionGeneration) throw e;
      runInAction(
        'HardwareWalletsStore:: set Transaction verifying failed',
        () => {
          this.hwDeviceStatus = HwDeviceStatuses.VERIFYING_TRANSACTION_FAILED;
        }
      );
      this.releaseWalletSendLease();
      throw e;
    }
  };
  @action
  establishHardwareWalletConnection = async () => {
    runInAction('HardwareWalletsStore:: set HW device CONNECTING', () => {
      this.hwDeviceStatus = HwDeviceStatuses.CONNECTING;
    });
    const { hardwareWalletDevices, hardwareWalletsConnectionData } = this;
    logger.debug('[HW-DEBUG] HWStore - establishHardwareWalletConnection', {
      hardwareWalletDevices: toJS(hardwareWalletDevices),
      hardwareWalletsConnectionData: toJS(hardwareWalletsConnectionData),
      activeDelegationWalletId: toJS(this.activeDelegationWalletId),
      isTransactionInitiated: toJS(this.isTransactionInitiated),
    });

    try {
      // Check if active wallet exist - this means that hw exist but we need to check if relevant device connected to it
      let recognizedPairedHardwareWallet;
      let relatedConnectionData;
      let activeWalletId;

      if (
        (this.activeDelegationWalletId || this.activeVotingWalletId) &&
        this.isTransactionInitiated
      ) {
        // Active wallet can be different that wallet we want to delegate
        if (this.activeDelegationWalletId) {
          activeWalletId = this.activeDelegationWalletId;
        }

        if (this.activeVotingWalletId) {
          activeWalletId = this.activeVotingWalletId;
        }
      } else {
        // For regular tx we are using active wallet
        activeWalletId = get(this.stores.wallets, ['active', 'id']);
      }

      if (activeWalletId) {
        // Check if device connected to wallet
        // @ts-ignore ts-migrate(2554) FIXME: Expected 2 arguments, but got 1.
        logger.debug('[HW-DEBUG] HWStore - active wallet exists');
        recognizedPairedHardwareWallet = find(
          hardwareWalletDevices,
          // @ts-ignore ts-migrate(2339) FIXME: Property 'paired' does not exist on type 'Hardware... Remove this comment to see the full error message
          (recognizedDevice) => recognizedDevice.paired === activeWalletId
        );
        relatedConnectionData = find(
          hardwareWalletsConnectionData,
          (connection) => connection.id === activeWalletId
        );
      }

      const lastUnpairedDevice = this.getLastUnpairedDevice();

      // @ts-ignore ts-migrate(2554) FIXME: Expected 2 arguments, but got 1.
      logger.info(
        '[HW-DEBUG] HWStore - establishHardwareWalletConnection:: START',
        {
          lastUnpairedDevice: toJS(lastUnpairedDevice),
        }
      );
      // Tx Special cases!
      // This means that transaction needs to be signed but we don't know device connected to Software wallet
      let transportDevice;

      if (this.isTransactionInitiated || this.isAddressVerificationInitiated) {
        // @ts-ignore ts-migrate(2554) FIXME: Expected 2 arguments, but got 1.
        logger.info(
          '[HW-DEBUG] HWStore - Establish connection:: New Transaction / Address verification initiated - check device'
        );

        // Return device that belongs to active hardware wallet if is already plugged-in
        if (
          recognizedPairedHardwareWallet &&
          this.getConnectedHardwareWalletDevice(
            recognizedPairedHardwareWallet as unknown as TransportDevice
          )
        ) {
          const liveDevice = this.getConnectedHardwareWalletDevice(
            recognizedPairedHardwareWallet as unknown as TransportDevice
          );
          recognizedPairedHardwareWallet = {
            ...recognizedPairedHardwareWallet,
            path: liveDevice.path,
          };
          // @ts-ignore ts-migrate(2554) FIXME: Expected 2 arguments, but got 1.
          logger.debug(
            '[HW-DEBUG] HWStore - Establish connection:: New Transaction / Address verification initiated - Recognized device found'
          );
          logger.debug('[HW-DEBUG] HWStore - Set transport device 1', {
            recognizedPairedHardwareWallet: toJS(
              recognizedPairedHardwareWallet
            ),
          });
          runInAction('HardwareWalletsStore:: Set transport device', () => {
            this.transportDevice = recognizedPairedHardwareWallet;
          });
          // Resume the paired operation; identification is reserved for import.
          const isTrezor =
            recognizedPairedHardwareWallet.deviceType === DeviceTypes.TREZOR;

          if (this.isExportKeyAborted) {
            if (isTrezor) {
              await this._resumePairedOperation({
                address: this.unfinishedWalletAddressVerification,
                walletId: activeWalletId,
                path: recognizedPairedHardwareWallet.path,
                isTrezor: true,
              });
            } else {
              this.useCardanoAppInterval(
                recognizedPairedHardwareWallet.path,
                activeWalletId,
                this.unfinishedWalletAddressVerification
              );
            }
          }

          // End of special case
          return recognizedPairedHardwareWallet;
        }

        // Device not recognized or not plugged-in. Wait for next device (check by device type)
        const relatedConnectionDataDeviceType = get(relatedConnectionData, [
          'device',
          'deviceType',
        ]);
        const isTrezor = relatedConnectionDataDeviceType === DeviceTypes.TREZOR;
        let lastDeviceTransport = null;

        if (relatedConnectionDataDeviceType) {
          // @ts-ignore ts-migrate(2554) FIXME: Expected 2 arguments, but got 1.
          logger.debug(
            '[HW-DEBUG] HWStore - Connect - New Transaction / Address verification initiated - return last device'
          );
          // @ts-ignore
          lastDeviceTransport = await getHardwareWalletTransportChannel.request(
            {
              devicePath: null,
              // Use last plugged device
              isTrezor,
            }
          );
          logger.debug('[HW-DEBUG] HWStore - Set transport device 2', {
            lastDeviceTransport: toJS(lastDeviceTransport),
          });
          runInAction('HardwareWalletsStore:: Set transport device', () => {
            this.transportDevice = lastDeviceTransport;
          });

          // Special case when Pub key export rejected by the user and then device reconnected
          // Force export again and proceed (continue) with last action
          if (this.isExportKeyAborted) {
            if (isTrezor) {
              await this._identifyAndHandleAssociatedWallet({
                address: this.unfinishedWalletAddressVerification,
                expectedWalletId: activeWalletId,
                path: lastDeviceTransport.path,
              });
            } else {
              this.useCardanoAppInterval(
                lastDeviceTransport.path,
                activeWalletId,
                this.unfinishedWalletAddressVerification
              );
            }
          } // End of special case
        }

        logger.debug('[HW-DEBUG] HWStore - return lastDeviceTransport', {
          lastDeviceTransport: toJS(lastDeviceTransport),
        });

        return lastDeviceTransport;
      }

      // End of Tx Special cases!
      // Cases for wallet create / restore
      // it is triggered after flag activation "isListeningForDevice"
      if (lastUnpairedDevice) {
        // @ts-ignore ts-migrate(2554) FIXME: Expected 2 arguments, but got 1.
        logger.debug(
          '[HW-DEBUG] HWStore - establishHardwareWalletConnection:: Start process with last UNPAIRED device'
        );
        // Start listeners for specific (last plugged) device
        let devicePath = null;
        let isTrezor = false;

        if (lastUnpairedDevice) {
          // @ts-ignore ts-migrate(2339) FIXME: Property 'path' does not exist on type 'HardwareWa... Remove this comment to see the full error message
          devicePath = lastUnpairedDevice.path;
          isTrezor = lastUnpairedDevice.deviceType === DeviceTypes.TREZOR;
        }

        // @ts-ignore ts-migrate(2554) FIXME: Expected 2 arguments, but got 1.
        logger.debug(
          '[HW-DEBUG] HWStore - establishHardwareWalletConnection:: Listening for device'
        );

        if (lastUnpairedDevice.deviceType === DeviceTypes.TREZOR) {
          transportDevice = await getHardwareWalletTransportChannel.request({
            devicePath,
            isTrezor,
          });
        } else {
          logger.debug(
            '[HW-DEBUG] HWStore - establishHardwareWalletConnection:: wait for new ledger devices'
          );

          const ledgerDevice = await this.waitForLedgerTransportDevice();

          this.stopCardanoAdaAppFetchPoller();
          // @ts-ignore ts-migrate(2554) FIXME: Expected 5 arguments, but got 3.
          this.useCardanoAppInterval(ledgerDevice.path);
          return null;
        }

        // @ts-ignore ts-migrate(2554) FIXME: Expected 2 arguments, but got 1.
        logger.debug('[HW-DEBUG] HWStore - Transport retrieved');
      } else {
        // @ts-ignore ts-migrate(2554) FIXME: Expected 2 arguments, but got 1.
        logger.debug(
          '[HW-DEBUG] HWStore - establishHardwareWalletConnection:: Set device listener'
        );
        runInAction('HardwareWalletsStore:: set device listener', () => {
          this.isListeningForDevice = true;
        });
        return null;
      }

      // End of Cases for wallet create / restore
      // @ts-ignore ts-migrate(2554) FIXME: Expected 2 arguments, but got 1.
      logger.debug(
        '[HW-DEBUG] HWStore - establishHardwareWalletConnection:: start process with known transport'
      );

      if (transportDevice) {
        const { deviceType, firmwareVersion } = transportDevice;

        // Check if device is supported
        if (
          (deviceType === DeviceTypes.TREZOR && !DeviceModels.TREZOR_T) ||
          (deviceType === DeviceTypes.LEDGER &&
            !DeviceModels.LEDGER_NANO_S &&
            !DeviceModels.LEDGER_NANO_S_PLUS &&
            !DeviceModels.LEDGER_NANO_X)
        ) {
          runInAction(
            'HardwareWalletsStore:: set HW device CONNECTING FAILED - device not supported',
            () => {
              this.hwDeviceStatus = HwDeviceStatuses.UNSUPPORTED_DEVICE;
            }
          );
          throw new Error('Device not Supported!');
        }

        // @TODO - missing firmware version for LEDGER
        // Check Firmware version
        if (deviceType === DeviceTypes.TREZOR) {
          const minFirmwareVersion =
            deviceType === DeviceTypes.TREZOR
              ? MINIMAL_TREZOR_FIRMWARE_VERSION
              : MINIMAL_LEDGER_FIRMWARE_VERSION;
          const isFirmwareVersionValid = semver.gte(
            firmwareVersion,
            minFirmwareVersion
          );

          if (!isFirmwareVersionValid) {
            runInAction(
              'HardwareWalletsStore:: set HW device CONNECTING FAILED - wrong firmware',
              () => {
                this.hwDeviceStatus = HwDeviceStatuses.WRONG_FIRMWARE;
              }
            );
            throw new Error(
              `Firmware must be ${minFirmwareVersion} or greater!`
            );
          }
        }

        // All Checks pass - mark device as connected (set transport device for this session)
        logger.debug('[HW-DEBUG] HWStore - Set transport device 3', {
          transportDevice: toJS(transportDevice),
        });
        runInAction('HardwareWalletsStore:: set HW device CONNECTED', () => {
          this.transportDevice = transportDevice;
        });

        if (deviceType === DeviceTypes.TREZOR) {
          await this._identifyAndHandleAssociatedWallet({
            path: transportDevice.path,
          });
        } else {
          // @ts-ignore ts-migrate(2554) FIXME: Expected 2 arguments, but got 1.
          logger.debug('[HW-DEBUG] HWStore - START cardano app poller');
          // Start poller to recognize if Cardano App is launched on device
          const devicePath = transportDevice.path;
          // @ts-ignore ts-migrate(2554) FIXME: Expected 2 arguments, but got 1.
          logger.debug(
            '[HW-DEBUG] HWStore - getCardanoAdaApp - from  establishHardwareWalletConnection',
            {
              devicePath,
              connectedHardwareWalletsDevices: Array.from(
                this.connectedHardwareWalletsDevices.keys()
              ),
            }
          );
          this.stopCardanoAdaAppFetchPoller();
          // @ts-ignore ts-migrate(2554) FIXME: Expected 5 arguments, but got 3.
          this.useCardanoAppInterval(devicePath);
        }
      } else {
        runInAction(
          'HardwareWalletsStore:: set HW device CONNECTING FAILED',
          () => {
            this.hwDeviceStatus = HwDeviceStatuses.CONNECTING_FAILED;
          }
        );
        throw new Error('Device not found');
      }

      return transportDevice;
    } catch (e) {
      if (e.statusCode === 28177) {
        throw new Error('Device is locked');
      }

      if (e.id === 'TransportLocked') {
        throw new Error('Transport Failure');
      }

      if (e.code === 'Transport_Missing' && !this.isTrezorBridgeInstalled) {
        runInAction(
          'HardwareWalletsStore:: set HW device CONNECTING FAILED',
          () => {
            this.hwDeviceStatus = HwDeviceStatuses.TREZOR_BRIDGE_FAILURE;
          }
        );
        throw new Error('Trezor Bridge not installed!');
      }

      throw e;
    }
  };
  // Ledger method only
  @action
  getCardanoAdaApp = async (params: {
    path: string | null | undefined;
    walletId?: string;
    address?: WalletAddress | null | undefined;
    product?: string;
  }) => {
    const { path, walletId, address, product } = params;
    logger.debug(
      '[HW-DEBUG] HWStore - START FUNCTION getCardanoAdaApp PARAMS: ',
      {
        walletId,
        path,
        address,
      }
    );
    this.hwDeviceStatus = HwDeviceStatuses.LAUNCHING_CARDANO_APP;

    try {
      const cardanoAdaApp = await getCardanoAdaAppChannel.request({
        path,
        product,
      });
      logger.debug(
        '[HW-DEBUG] HWStore - cardanoAdaApp RESPONSE: ',
        toJS(cardanoAdaApp)
      );
      // Cardano app recognized, stop poller
      this.stopCardanoAdaAppFetchPoller();

      if (cardanoAdaApp) {
        // @ts-ignore ts-migrate(2554) FIXME: Expected 2 arguments, but got 1.
        logger.debug('[HW-DEBUG] HWStore - cardanoAdaApp - Set device');
        // Check is Cardano App version supported
        const cardanoAppVersion = `${cardanoAdaApp.major}.${cardanoAdaApp.minor}.${cardanoAdaApp.patch}`;
        if (path) this.ledgerAppVersions.set(path, cardanoAppVersion);
        const isValidAppVersion = semver.gte(
          cardanoAppVersion,
          MINIMAL_CARDANO_APP_VERSION
        );

        if (!isValidAppVersion) {
          runInAction(
            'HardwareWalletsStore:: set HW device CONNECTING FAILED - wrong firmware',
            () => {
              this.hwDeviceStatus = HwDeviceStatuses.WRONG_CARDANO_APP_VERSION;
            }
          );
          throw new Error(
            `Cardano app must be ${MINIMAL_CARDANO_APP_VERSION} or greater!`
          );
        }

        if (walletId) {
          await this._resumePairedOperation({
            walletId,
            path,
            address,
            isTrezor: false,
          });
          return;
        }

        await this._identifyAndHandleAssociatedWallet({
          address,
          expectedWalletId: walletId,
          path,
        });
      }
    } catch (error) {
      logger.debug('[HW-DEBUG] HWStore - Cardano app fetching error', {
        error: toJS(error),
      });
      const isDeviceBusy = includes(error.message, 'Ledger Device is busy');

      if (isDeviceBusy) {
        // Keep isTransactionInitiated active & Set new device listener by initiating transaction
        // Show message to reconnect proper software wallet device pair
        this.stopCardanoAdaAppFetchPoller();
        logger.debug('[HW-DEBUG] Device is busy: ', {
          walletId,
          error,
          address,
          isTransactionInitiated: this.isTransactionInitiated,
          isAddressVerificationInitiated: this.isAddressVerificationInitiated,
        });
        runInAction(
          'HardwareWalletsStore:: set HW device CONNECTING FAILED',
          () => {
            this.hwDeviceStatus = HwDeviceStatuses.CONNECTING_FAILED;
            this.activeDevicePath = null;
            this.unfinishedWalletTxSigning = this.isTransactionInitiated
              ? walletId
              : null;
            this.unfinishedWalletAddressVerification = this
              .isAddressVerificationInitiated
              ? address
              : null;
          }
        );
      }

      if (
        error.code === DEVICE_NOT_CONNECTED &&
        !this.isTransactionInitiated &&
        !this.isAddressVerificationInitiated &&
        !this.isWalletPairingInitiated
      ) {
        // Special case. E.g. device unplugged before cardano app is opened
        // Stop poller and re-initiate connecting state / don't kill devices listener
        logger.info(
          '[HW-DEBUG] HW Store::getCardanoAdaApp::DEVICE_NOT_CONNECTED'
        );
        this.stopCardanoAdaAppFetchPoller();
        runInAction(
          'HardwareWalletsStore:: Re-run initiated connection',
          () => {
            this.hwDeviceStatus = HwDeviceStatuses.CONNECTING;
            this.isListeningForDevice = true;
          }
        );
      } else if (error.code === 'DEVICE_PATH_CHANGED' && error.path) {
        // Special case on Windows where device path changes after opening Cardano app
        // Stop poller and re-initiate connecting state / don't kill devices listener
        this.stopCardanoAdaAppFetchPoller();
        const pairedDevice = find(
          this.hardwareWalletDevices,
          // @ts-ignore ts-migrate(2339) FIXME: Property 'path' does not exist on type 'HardwareWa... Remove this comment to see the full error message
          (recognizedDevice) => recognizedDevice.path === path
        );

        logger.info(
          '[HW-DEBUG] HW Store::getCardanoAdaApp::DEVICE_PATH_CHANGED',
          {
            path,
            newPath: error.path,
            pairedDevice,
            walletId,
          }
        );

        if (this.isWalletPairingInitiated) {
          logger.info(
            '[HW-DEBUG] HW Store::getCardanoAdaApp::wallet pairing::Retry with new path',
            {
              newPath: error.path,
            }
          );
          this.useCardanoAppInterval(error.path, walletId, address);
          return;
        }

        if (
          !pairedDevice &&
          walletId &&
          (this.isTransactionInitiated || this.isAddressVerificationInitiated)
        ) {
          this.useCardanoAppInterval(error.path, walletId, address);
          throw error;
        }
        // Update device with new path - LC
        await this._setHardwareWalletDevice({
          deviceId: pairedDevice.id,
          // @ts-ignore ts-migrate(2322) FIXME: Type '{ path: any; isPending: false; id: string; d... Remove this comment to see the full error message
          data: { ...pairedDevice, path: error.path, isPending: false },
        });
        // Update connected wallet data with new path - LC
        if (walletId) {
          // @ts-ignore ts-migrate(2554) FIXME: Expected 2 arguments, but got 1.
          logger.debug('[HW-DEBUG] Update connected wallet data with new path');
          const hardwareWalletConnectionData = get(
            this.hardwareWalletsConnectionData,
            walletId
          );

          if (hardwareWalletConnectionData) {
            // @ts-ignore ts-migrate(2554) FIXME: Expected 2 arguments, but got 1.
            logger.debug(
              '[HW-DEBUG] Update connected wallet data with new path - Set to LC'
            );
            await this._setHardwareWalletLocalData({
              walletId,
              data: {
                ...hardwareWalletConnectionData,
                // @ts-ignore ts-migrate(2322) FIXME: Type '{ path: any; device: { path: any; deviceId: ... Remove this comment to see the full error message
                path: error.path,
                device: {
                  ...hardwareWalletConnectionData.device,
                  path: error.path,
                },
              },
            });
          }
        }

        if (
          this.isTransactionInitiated ||
          this.isAddressVerificationInitiated
        ) {
          // @ts-ignore ts-migrate(2554) FIXME: Expected 2 arguments, but got 1.
          logger.debug(
            '[HW-DEBUG] Update connected wallet data with new path - Set to LC'
          );
          runInAction(
            'HardwareWalletsStore:: Change active device path for Transaction send',
            () => {
              this.activeDevicePath = error.path;
            }
          );
        }

        this.useCardanoAppInterval(error.path, walletId, address);
      }

      throw error;
    }
  };
  isAddressVerificationEnabled = (walletId: string) => {
    const hardwareWalletConnectionData = get(
      this.hardwareWalletsConnectionData,
      walletId,
      {}
    );
    const deviceType = get(hardwareWalletConnectionData, [
      'device',
      'deviceType',
    ]);
    return deviceType === DeviceTypes.LEDGER;
  };
  initiateAddressVerification = async (
    address: WalletAddress,
    path: string | null | undefined
  ) => {
    if (this.isAddressVerificationInitiated) return;
    logger.debug('[HW-DEBUG] HWStore - Initiate Address Verification: ', {
      address: toJS(address),
      path,
    });
    runInAction('HardwareWalletsStore:: Initiate Address Verification', () => {
      this.isAddressVerificationInitiated = true;
      this.unfinishedWalletAddressVerification = address;
      this.hwDeviceStatus = HwDeviceStatuses.CONNECTING;
    });

    const walletId = get(this.stores.wallets, ['active', 'id']);
    const hardwareWalletConnectionData = get(
      this.hardwareWalletsConnectionData,
      walletId
    );
    logger.debug('[HW-DEBUG] HWStore - Verify address with wallet: ', {
      walletId,
    });
    // Guard against potential null value
    if (!hardwareWalletConnectionData)
      throw new Error('Wallet not paired or Device not connected');
    const { device } = hardwareWalletConnectionData;
    const disconnected = !this.isHardwareWalletConnected(walletId);
    const { deviceType } = device;
    let devicePath =
      this.getConnectedHardwareWalletDevice(
        device,
        hardwareWalletConnectionData.path
      )?.path ||
      path ||
      // @ts-ignore ts-migrate(2339) FIXME: Property 'path' does not exist on type 'HardwareWa... Remove this comment to see the full error message
      hardwareWalletConnectionData.path ||
      hardwareWalletConnectionData.device.path;
    logger.debug(
      '[HW-DEBUG] HWStore - Verify address - check is device connected: ',
      {
        disconnected,
        deviceType,
        devicePath,
      }
    );
    let transportDevice;

    if (disconnected) {
      // @ts-ignore ts-migrate(2554) FIXME: Expected 2 arguments, but got 1.
      logger.debug('[HW-DEBUG] CHECK FOR NEXT device');

      try {
        if (deviceType === DeviceTypes.LEDGER) {
          logger.info(
            '[HW-DEBUG] HW STORE::initiateAddressVerification:: wait for ledger devices'
          );
          await this.waitForLedgerDevicesToConnect();
          transportDevice = await this.establishHardwareWalletConnection();
        } else {
          transportDevice = await this.establishHardwareWalletConnection();
        }

        if (transportDevice) {
          devicePath = transportDevice.path;
          logger.debug('[HW-DEBUG] HWStore - Set transport device 4', {
            transportDevice: toJS(transportDevice),
          });
          runInAction(
            'HardwareWalletsStore:: Set transport device for tx init',
            () => {
              this.transportDevice = transportDevice;
            }
          );
        }
      } catch (e) {
        // @ts-ignore ts-migrate(2554) FIXME: Expected 2 arguments, but got 1.
        logger.debug('[HW-DEBUG] HWStore - Establishing connection failed');
      }
    } else if (deviceType === DeviceTypes.LEDGER) {
      const connectedDevice = await this.waitForLedgerDevicesToConnect();
      devicePath = connectedDevice.path;

      if (!transportDevice) {
        transportDevice = await this.establishHardwareWalletConnection();
        logger.debug(
          '[HW-DEBUG] HWStore - Set transport device for ledger device',
          {
            transportDevice: toJS(transportDevice),
          }
        );
      }

      runInAction(
        'HardwareWalletsStore:: Set transport device from tx init',
        () => {
          this.transportDevice = transportDevice;
        }
      );
    }

    if (deviceType === DeviceTypes.TREZOR) {
      logger.debug('[HW-DEBUG] Verify Address with Trezor: ', {
        address: toJS(address),
      });

      if (!transportDevice) {
        transportDevice = await this.establishHardwareWalletConnection();
        logger.debug('[HW-DEBUG] HWStore - Set transport device 4', {
          transportDevice: toJS(transportDevice),
        });
      }

      runInAction(
        'HardwareWalletsStore:: Set transport device from tx init',
        () => {
          this.transportDevice = transportDevice;
        }
      );
      const newConnectionData = get(
        this.hardwareWalletsConnectionData,
        walletId
      );
      const activeDevice =
        find(
          this.hardwareWalletDevices,
          // @ts-ignore ts-migrate(2339) FIXME: Property 'paired' does not exist on type 'Hardware... Remove this comment to see the full error message
          (hardwareWalletDevice) => hardwareWalletDevice.paired === walletId
        ) || {};
      // @ts-ignore ts-migrate(2339) FIXME: Property 'path' does not exist on type '{}'.
      devicePath = activeDevice.path || path || newConnectionData.path || null;

      await this._resumePairedOperation({
        walletId,
        path: devicePath,
        address,
        isTrezor: true,
      });
    } else {
      logger.debug('[HW-DEBUG] Verify Address with Ledger: ', {
        address: toJS(address),
        devicePath,
      });
      this.stopCardanoAdaAppFetchPoller();
      this.useCardanoAppInterval(devicePath, walletId, address);
    }
  };
  @action
  verifyAddress = async (params: {
    address: WalletAddress;
    path: string | null | undefined;
    isTrezor: boolean;
  }) => {
    // @ts-ignore ts-migrate(2554) FIXME: Expected 2 arguments, but got 1.
    logger.debug('[HW-DEBUG] - VERIFY Address');
    const { address, path, isTrezor } = params;
    this.hwDeviceStatus = HwDeviceStatuses.VERIFYING_ADDRESS;
    this.tempAddressToVerify = params;

    try {
      const derivedAddress = await deriveAddressChannel.request({
        devicePath: path,
        isTrezor,
        addressType: AddressType.BASE_PAYMENT_KEY_STAKE_KEY,
        spendingPathStr: address.spendingPath,
        stakingPathStr: `${SHELLEY_PURPOSE_INDEX}'/${ADA_COIN_TYPE}'/0'/2/0`,
        networkId: hardwareWalletsNetworkConfig.networkId,
        protocolMagic: hardwareWalletsNetworkConfig.protocolMagic,
      });
      if (this.tempAddressToVerify !== params) return;

      if (derivedAddress === address.id) {
        logger.debug('[HW-DEBUG] HWStore - Address successfully verified', {
          address: derivedAddress,
        });

        if (isTrezor) {
          runInAction(
            'HardwareWalletsStore:: Address Verified and is correct - Trezor',
            () => {
              this.isAddressDerived = true;
              this.isAddressChecked = true;
              this.isListeningForDevice = false;
              this.hwDeviceStatus =
                HwDeviceStatuses.VERIFYING_ADDRESS_CONFIRMATION;
            }
          );
        } else {
          runInAction(
            'HardwareWalletsStore:: Address Verified and is correct - Ledger',
            () => {
              this.isAddressDerived = true;
            }
          );
          await this.showAddress(params);
        }

        this.analytics.sendEvent(
          EventCategories.WALLETS,
          'Verified wallet address with hardware wallet'
        );
      } else {
        runInAction(
          'HardwareWalletsStore:: Address Verified but not correct',
          () => {
            this.isAddressDerived = false;
            this.isAddressChecked = false;
            this.isAddressCorrect = false;
            this.hwDeviceStatus = HwDeviceStatuses.VERIFYING_ADDRESS_FAILED;
          }
        );
      }
    } catch (error) {
      if (this.tempAddressToVerify !== params) return;
      // @ts-ignore ts-migrate(2554) FIXME: Expected 2 arguments, but got 1.
      logger.debug('[HW-DEBUG] HWStore - Verifying address error');

      /**
       * ============  Verifying aborted  =============
       * e.statusCode === 28169
       * ============  Verifying cancelled - device unplugged during action  =============
       * e.name === DisconnectedDevice // Ledger
       */
      const isCancelled =
        isLedgerUserRejection(error) ||
        error.code === 'Failure_ActionCancelled';
      const isAborted =
        error.name === 'DisconnectedDevice' ||
        error.error === 'device disconnected during action';
      logger.debug('[HW-DEBUG] HWStore - Verifying error case: ', {
        isCancelled,
        isAborted,
      });

      if (isCancelled || isAborted) {
        // @ts-ignore ts-migrate(2554) FIXME: Expected 2 arguments, but got 1.
        logger.debug(
          '[HW-DEBUG] HWStore - verifyAddress:: WAIT FOR ANOTHER DEVICE'
        );
        // Special case. E.g. device unplugged before cardano app is opened
        // Stop poller and re-initiate connecting state / don't kill devices listener
        this.stopCardanoAdaAppFetchPoller();
        runInAction(
          'HardwareWalletsStore:: Re-run initiated connection',
          () => {
            this.isAddressDerived = false;
            this.isAddressChecked = false;
            this.isAddressCorrect = false;
            this.isListeningForDevice = true;
            this.hwDeviceStatus = HwDeviceStatuses.VERIFYING_ADDRESS_ABORTED;
          }
        );
      } else {
        runInAction('HardwareWalletsStore:: Cannot Verify Address', () => {
          this.hwDeviceStatus = HwDeviceStatuses.VERIFYING_ADDRESS_FAILED;
          this.isAddressDerived = false;
          this.isAddressChecked = false;
          this.isAddressCorrect = false;
        });
      }
    }
  };

  @action
  initiateWalletPairing = () => {
    logger.debug('[HW-DEBUG] HWStore::initiateWalletPairing');
    this.pairingGeneration += 1;
    this.extendedPublicKey = null;

    this.isWalletPairingInitiated = true;

    this.establishHardwareWalletConnection();
  };

  @action
  resetWalletPairing = async () => {
    this.pairingGeneration += 1;
    this.extendedPublicKey = null;
    this.stopCardanoAdaAppFetchPoller();

    this.isWalletPairingInitiated = false;

    return this.cleanUpPendingDevices();
  };

  @action
  showAddress = async (params: {
    address: WalletAddress;
    path: string | null | undefined;
    isTrezor: boolean;
  }) => {
    // @ts-ignore ts-migrate(2554) FIXME: Expected 2 arguments, but got 1.
    logger.debug('[HW-DEBUG] - SHOW Address');
    const { address, path, isTrezor } = params;

    await showAddressChannel.request({
      devicePath: path,
      isTrezor,
      addressType: AddressType.BASE_PAYMENT_KEY_STAKE_KEY,
      spendingPathStr: address.spendingPath,
      stakingPathStr: `${SHELLEY_PURPOSE_INDEX}'/${ADA_COIN_TYPE}'/0'/2/0`,
      networkId: hardwareWalletsNetworkConfig.networkId,
      protocolMagic: hardwareWalletsNetworkConfig.protocolMagic,
    });
    if (this.tempAddressToVerify !== params) return;
    runInAction('HardwareWalletsStore:: Address show process finished', () => {
      this.isAddressChecked = true;
      this.isListeningForDevice = true;
      this.hwDeviceStatus = HwDeviceStatuses.VERIFYING_ADDRESS_CONFIRMATION;
    });
  };
  @action
  setAddressVerificationCheckStatus = (
    checkStatus: AddressVerificationCheckStatus
  ) => {
    // Yes / No - Reverify / No - Invalid
    if (checkStatus === AddressVerificationCheckStatuses.VALID) {
      runInAction(
        'HardwareWalletsStore:: Set address verification status CORRECT',
        () => {
          this.isAddressCorrect = true;
          this.isListeningForDevice = true;
          this.hwDeviceStatus = HwDeviceStatuses.VERIFYING_ADDRESS_SUCCEEDED;
        }
      );
    }

    if (checkStatus === AddressVerificationCheckStatuses.INVALID) {
      runInAction(
        'HardwareWalletsStore:: Set address verification status CORRECT',
        () => {
          this.isAddressCorrect = false;
          this.isListeningForDevice = true;
          this.hwDeviceStatus = HwDeviceStatuses.VERIFYING_ADDRESS_ABORTED;
        }
      );
    }

    if (checkStatus === AddressVerificationCheckStatuses.REVERIFY) {
      runInAction(
        'HardwareWalletsStore:: Set address verification status CORRECT',
        () => {
          this.isAddressDerived = false;
          this.isAddressChecked = false;
          this.isAddressCorrect = null;
          this.isListeningForDevice = true;
        }
      );
      this.verifyAddress(this.tempAddressToVerify);
    }
  };

  waitForLedgerTransportDevice = async () => {
    const ledgerDevice = await this.waitForLedgerDevicesToConnect();

    logger.debug(
      '[HW-DEBUG] HWStore::getLedgerTransportDevice::Use ledger device as transport',
      {
        transportDevice: toJS(ledgerDevice),
      }
    );

    runInAction('HardwareWalletsStore:: set HW transportDevice', () => {
      this.transportDevice = ledgerDevice;
    });

    return ledgerDevice;
  };

  @action
  _resetInitiatedConnection = ({ isAborted }: ResetInitiatedConnectionArgs) => {
    runInAction('HardwareWalletsStore:: Re-run initiated connection', () => {
      this.hwDeviceStatus = isAborted
        ? HwDeviceStatuses.CONNECTING
        : HwDeviceStatuses.EXPORTING_PUBLIC_KEY_FAILED;
      this.isListeningForDevice = true;
      this.isExportKeyAborted = true;
    });
  };

  @action
  _requestExtendedPublicKey = async (
    forcedPath?: string | null,
    walletId?: string,
    address?: WalletAddress | null
  ): Promise<HardwareWalletExtendedPublicKeyResponse> => {
    const generation = this.pairingGeneration;
    logger.debug('[HW-DEBUG] HWStore - extendedPublicKey', {
      forcedPath,
      walletId,
      address: toJS(address),
    });
    this.hwDeviceStatus = HwDeviceStatuses.EXPORTING_PUBLIC_KEY;
    const { transportDevice } = this;

    if (!transportDevice) {
      logger.debug(
        '[HW-DEBUG] HWStore::_requestExtendedPublicKey:: Device not recognized '
      );

      throw new Error(
        'Can not export extended public key: Device not recognized!'
      );
    }

    const { deviceType, path } = transportDevice;
    const isTrezor = deviceType === DeviceTypes.TREZOR;
    const devicePath = forcedPath || path;

    try {
      return await getExtendedPublicKeyChannel.request({
        path: "1852'/1815'/0'",
        // Shelley 1852 ADA 1815 indicator for account '0'
        isTrezor,
        devicePath,
      });
    } catch (error) {
      if (generation !== this.pairingGeneration) throw error;
      // @ts-ignore ts-migrate(2554) FIXME: Expected 2 arguments, but got 1.
      logger.debug('[HW-DEBUG] HWStore - Export key error');

      /**
       * ============  Exporting aborted  =============
       * e.statusCode === 28169 // Ledger
       * e.code === 'Failure_ActionCancelled' // Trezor
       * ============  Exporting cancelled - device unplugged during action  =============
       * e.name === DisconnectedDevice // Ledger
       * e.error === 'device disconnected during action' // Trezor
       */
      const isCancelled =
        isLedgerUserRejection(error) ||
        error.code === 'Failure_ActionCancelled';
      const isAborted =
        error.name === 'DisconnectedDevice' ||
        error.error === 'device disconnected during action';
      logger.debug('[HW-DEBUG] HWStore - Export error case: ', {
        isCancelled,
        isAborted,
      });

      if (isCancelled || isAborted) {
        // @ts-ignore ts-migrate(2554) FIXME: Expected 2 arguments, but got 1.
        logger.debug('[HW-DEBUG] HWStore - Export:: WAIT FOR ANOTHER DEVICE');

        // Special case. E.g. device unplugged before cardano app is opened
        // Stop poller and re-initiate connecting state / don't kill devices listener
        if (isCancelled && isTrezor) {
          // Skip Trezor device-change events when rejected
          setTimeout(() => {
            if (generation !== this.pairingGeneration) return;
            // @ts-ignore ts-migrate(2554) FIXME: Expected 2 arguments, but got 1.
            logger.debug('[HW-DEBUG] NOW RESET');
            this._resetInitiatedConnection({ isAborted });
          }, 2000);
        } else {
          this.stopCardanoAdaAppFetchPoller();
          this._resetInitiatedConnection({ isAborted });
        }
      } else {
        runInAction(
          'HardwareWalletsStore:: Cannot export extended public key',
          () => {
            this.hwDeviceStatus = HwDeviceStatuses.EXPORTING_PUBLIC_KEY_FAILED;
          }
        );
      }

      // Pass other errors to caller (establishHardwareWalletConnection() in this case) and handle additional actions if needed
      throw error;
    }
  };

  @action
  _findAssociatedWalletByExtendedPublicKey = async ({
    extendedPublicKey,
  }: FindAssociatedWalletByExtendedPublicKeyArgs): Promise<Wallet | null> => {
    const deviceId =
      extendedPublicKey?.deviceId || this.transportDevice.deviceId;
    logger.debug('[HW-DEBUG] HWStore - EXPORT - deviceID: ', {
      deviceId,
    });

    const hardwareWalletConnectionData = find(
      this.hardwareWalletsConnectionData,
      (hardwareWalletData) =>
        extendedPublicKey.chainCodeHex ===
          hardwareWalletData.extendedPublicKey.chainCodeHex &&
        extendedPublicKey.publicKeyHex ===
          hardwareWalletData.extendedPublicKey.publicKeyHex
    );

    return hardwareWalletConnectionData
      ? this.stores.wallets.getWalletById(hardwareWalletConnectionData.id)
      : null;
  };

  // Delete initiated (pending) device with this path since now is paired to wallet
  @action
  _deletePendingDeviceWithGivenPath = async ({
    path,
  }: DeletePendingDeviceWithGivenPathArgs) => {
    const device = find(
      this.hardwareWalletDevices,
      // @ts-ignore ts-migrate(2339) FIXME: Property 'path' does not exist on type 'HardwareWa... Remove this comment to see the full error message
      (device) => device.path === path
    );

    if (!device) return;

    logger.debug(
      '[HW-DEBUG] HWStore - __deletePendingDeviceWithGivenPath - UNSET Device with path: ',
      {
        deviceId: device.id,
      }
    );
    await this._unsetHardwareWalletDevice({
      deviceId: device.id,
    });
  };

  @action
  _discardConnectedDeviceAndReInitiateTransaction = ({
    walletId,
  }: DiscardConnectedDeviceAndReInitiateTransactionArgs = {}) => {
    // Keep isTransactionInitiated active & Set new device listener by initiating transaction
    // Show message to reconnect proper software wallet device pair
    logger.debug(
      '[HW-DEBUG] unfinishedWalletTxSigning SET: ',
      // @ts-ignore ts-migrate(2345) FIXME: Argument of type 'string' is not assignable to par... Remove this comment to see the full error message
      walletId
    );
    runInAction(
      'HardwareWalletsStore:: set HW device UNRECOGNIZED_WALLET',
      () => {
        this.hwDeviceStatus = HwDeviceStatuses.UNRECOGNIZED_WALLET;
        this.activeDevicePath = null;
        this.unfinishedWalletTxSigning = walletId;
        this.isExportKeyAborted = false;
      }
    );
  };

  @action
  _proceedWithTransactionAfterConnectingDevice = ({
    isTrezor,
    walletId,
    deviceId,
    devicePath,
  }: ProceedWithTransactionAfterConnectingDeviceArgs) => {
    logger.debug('[HW-DEBUG] HWStore - Transaction Initiated - Close: ', {
      walletId,
    });
    logger.debug('[HW-DEBUG] unfinishedWalletTxSigning UNSET');
    runInAction('HardwareWalletsStore:: Initiate transaction', () => {
      this.isTransactionInitiated = false;
      this.unfinishedWalletTxSigning = null;
      this.isExportKeyAborted = false;
    });
    if (this.txSignRequest.exactPayment) {
      const generation = this.transactionGeneration;
      this.signExactPayment(walletId).catch((error) => {
        if (generation !== this.transactionGeneration) return;
        this.releaseWalletSendLease();
        logger.error('[HW-DEBUG] HWStore:: exact transaction failed', {
          name: error?.name,
          message: error?.message,
          stack: error?.stack,
        });
        runInAction('HardwareWalletsStore:: exact transaction failed', () => {
          this.hwDeviceStatus = HwDeviceStatuses.VERIFYING_TRANSACTION_FAILED;
        });
      });
      return;
    }

    const generation = this.transactionGeneration;
    const signing = isTrezor
      ? this._signTransactionTrezor(walletId, deviceId)
      : this._signTransactionLedger(walletId, devicePath);
    signing.catch((error) => {
      if (generation !== this.transactionGeneration) return;
      this.releaseWalletSendLease();
      runInAction('HardwareWalletsStore:: transaction signing failed', () => {
        this.hwDeviceStatus = HwDeviceStatuses.VERIFYING_TRANSACTION_FAILED;
      });
      logger.error('[HW-DEBUG] HWStore:: transaction signing failed', {
        name: error?.name,
        message: error?.message,
      });
    });
  };

  @action
  _discardConnectedDeviceAndReInitiateAddressVerification = ({
    address,
    walletId,
  }: DiscardConnectedDeviceAndReInitiateAddressVerificationArgs) => {
    logger.debug('[HW-DEBUG] HWStore - Device not belongs to this wallet');
    // Show message to reconnect proper software wallet device pair
    logger.debug('[HW-DEBUG] unfinishedWalletAddressVerification SET: ', {
      walletId,
    });
    runInAction(
      'HardwareWalletsStore:: set HW device UNRECOGNIZED_WALLET',
      () => {
        this.isAddressVerificationInitiated = false;
        this.hwDeviceStatus = HwDeviceStatuses.UNRECOGNIZED_WALLET;
        this.activeDevicePath = null;
        this.unfinishedWalletAddressVerification = address;
        this.isExportKeyAborted = false;
      }
    );
  };

  @action
  _proceedWithAddressVerificationAfterConnectingDevice = ({
    address,
    devicePath,
    isTrezor,
    walletId,
  }: ProceedWithAddressVerificationAfterConnectingDeviceArgs) => {
    logger.debug('[HW-DEBUG] HWStore - Address Verification - Close: ', {
      walletId,
    });
    logger.debug('[HW-DEBUG] unfinishedWalletTxSigning UNSET');
    runInAction('HardwareWalletsStore:: Initiate transaction', () => {
      this.isAddressVerificationInitiated = false;
      this.unfinishedWalletAddressVerification = null;
      this.isExportKeyAborted = false;
    });

    this.verifyAddress({
      address,
      isTrezor,
      path: devicePath,
    });
  };

  @action
  _storeWalletDataInLocalStorageAndHandleTransactionOrAddressVerificationOrRouting =
    async ({
      address,
      associatedWallet,
      expectedWalletId,
      extendedPublicKey,
      path,
    }: HandleAssociatedWalletArgs) => {
      const { deviceType, deviceName, deviceModel } = this.transportDevice;
      const isTrezor = deviceType === DeviceTypes.TREZOR;
      const devicePath = path || this.transportDevice.path;
      const deviceId =
        extendedPublicKey.deviceId || this.transportDevice.deviceId;

      // Check if public key matches already restored hardware wallet public key
      // Update LC data and redirect to paired wallet
      logger.debug('[HW-DEBUG] HWStore - I have recognized wallet: ', {
        recognizedWallet: associatedWallet.id,
      });

      await this._setHardwareWalletLocalData({
        walletId: associatedWallet.id,
        data: {
          device: {
            ...get(this.hardwareWalletsConnectionData, [
              associatedWallet.id,
              'device',
            ]),
            deviceType,
            deviceModel,
            deviceName,
            path: devicePath,
          },
        },
      });

      await this._deletePendingDeviceWithGivenPath({ path });

      if (deviceId) {
        logger.debug('[HW-DEBUG] HWStore - SET device from key export: ', {
          deviceId,
        });

        this._setHardwareWalletDevice({
          deviceId,
          data: {
            // @ts-ignore ts-migrate(2322) FIXME: Type '{ deviceId: string; deviceType: DeviceType; ... Remove this comment to see the full error message
            deviceId,
            deviceType,
            deviceModel,
            deviceName,
            path: devicePath,
            paired: associatedWallet.id,
            // device paired with software wallet
            isPending: false,
          },
        });
      }

      // Prevent redirect / check if device is valid / proceed with tx
      if (this.isTransactionInitiated) {
        logger.debug(
          '[HW-DEBUG] HWStore - Re-initiate tx from _storeWalletDataInLocalStorageAndHandleTransactionOrAddressVerificationOrRouting: ',
          {
            expectedWalletId,
            recognizedWalletId: associatedWallet.id,
            deviceId,
            devicePath,
          }
        );

        // Check if sender wallet match transaction initialization
        if (!expectedWalletId || associatedWallet.id !== expectedWalletId) {
          logger.debug(
            '[HW-DEBUG] HWStore - Device not belongs to this wallet'
          );
          this._discardConnectedDeviceAndReInitiateTransaction({
            walletId: expectedWalletId,
          });
        } else {
          this._proceedWithTransactionAfterConnectingDevice({
            isTrezor,
            deviceId,
            devicePath,
            walletId: expectedWalletId,
          });
        }

        return;
      }

      // Prevent redirect / check if device is valid / proceed with address verification
      if (this.isAddressVerificationInitiated && address) {
        logger.debug(
          '[HW-DEBUG] HWStore - Re-initiate Address verification from _storeWalletDataInLocalStorageAndHandleTransactionOrAddressVerificationOrRouting: ',
          {
            address: toJS(address),
            devicePath,
            expectedWalletId,
            recognizedWalletId: associatedWallet.id,
            deviceId,
          }
        );

        if (!expectedWalletId || associatedWallet.id !== expectedWalletId) {
          logger.debug(
            '[HW-DEBUG] HWStore - Device not belongs to this wallet'
          );
          this._discardConnectedDeviceAndReInitiateAddressVerification({
            address,
            walletId: expectedWalletId,
          });
        } else {
          this._proceedWithAddressVerificationAfterConnectingDevice({
            address,
            devicePath,
            isTrezor,
            walletId: expectedWalletId,
          });
        }

        return;
      }

      // --> Else
      this.stores.wallets.goToWalletRoute(associatedWallet.id);
      this.actions.dialogs.closeActiveDialog.trigger();
    };

  @action
  _createNewWalletForRecognizedPendingDevice = async ({
    extendedPublicKey,
    path,
    walletName,
  }: CreateNewWalletForRecognizedPendingDeviceArgs) => {
    const generation = this.pairingGeneration;
    if (
      !this.isWalletPairingInitiated ||
      this.creatingPairingGeneration === generation
    )
      return;
    this.creatingPairingGeneration = generation;
    const { deviceType, deviceName, deviceModel } = this.transportDevice;
    const devicePath = path || this.transportDevice.path;
    const deviceId =
      extendedPublicKey.deviceId || this.transportDevice.deviceId;

    // Upstream pairing retains the device's default wallet name.
    logger.debug('[HW-DEBUG] HWStore - Initiate HW create / restore', {
      transportDevice: toJS(this.transportDevice),
      device: {
        deviceId,
        deviceType,
        deviceModel,
        deviceName,
        path: devicePath,
        firmwareVersion: null,
      },
    });
    try {
      await this.actions.wallets.createHardwareWallet.trigger({
        walletName:
          global.cip30Enabled && walletName
            ? walletName
            : deviceName || 'Hardware Wallet',
        extendedPublicKey,
        device: {
          deviceId,
          deviceType,
          deviceModel,
          deviceName,
          path: devicePath,
          firmwareVersion: null,
        },
      });
    } finally {
      if (this.creatingPairingGeneration === generation) {
        this.creatingPairingGeneration = null;
      }
    }
    if (generation !== this.pairingGeneration) return;
    logger.debug('[HW-DEBUG] HWStore - HW created / restored');
    // Get all Pending devices with this path and delete
    const recognizedPendingDevice = find(
      this.hardwareWalletDevices,
      // @ts-ignore ts-migrate(2339) FIXME: Property 'path' does not exist on type 'HardwareWa... Remove this comment to see the full error message
      (device) => device.path === devicePath
    );

    // @ts-ignore ts-migrate(2339) FIXME: Property 'isPending' does not exist on type 'Hardw... Remove this comment to see the full error message
    if (recognizedPendingDevice && recognizedPendingDevice.isPending) {
      logger.debug(
        '[HW-DEBUG] HWStore - Export key - UNSET Device with path: ',
        {
          path,
          recognizedPendingDevice: recognizedPendingDevice.id,
        }
      );
      await this._unsetHardwareWalletDevice({
        deviceId: recognizedPendingDevice.id,
      });
      if (generation !== this.pairingGeneration) return;
    }

    // @ts-ignore ts-migrate(2554) FIXME: Expected 1 arguments, but got 0.
    this.resetInitializedConnection();
    this._refreshHardwareWalletsLocalData();
    this._refreshHardwareWalletDevices();
    await this.resetWalletPairing();
  };

  @action
  createHardwareWallet = async (walletName: string) => {
    if (
      !global.cip30Enabled ||
      !this.isWalletPairingInitiated ||
      this.hwDeviceStatus !== HwDeviceStatuses.READY ||
      !this.extendedPublicKey
    ) {
      throw new Error('Can not create hardware wallet without a public key');
    }

    await this._createNewWalletForRecognizedPendingDevice({
      extendedPublicKey: this.extendedPublicKey,
      walletName,
    });
  };

  @action
  private _resumePairedOperation = async ({
    walletId,
    path,
    address,
    isTrezor,
  }: {
    walletId: string;
    path: string | null | undefined;
    address?: WalletAddress | null;
    isTrezor: boolean;
  }) => {
    const generation = this.transactionGeneration;
    try {
      const connection = get(this.hardwareWalletsConnectionData, walletId);
      const key = connection?.extendedPublicKey;
      const vendor = isTrezor ? DeviceTypes.TREZOR : DeviceTypes.LEDGER;
      if (
        !connection ||
        connection.device?.deviceType !== vendor ||
        !key ||
        !/^[0-9a-f]{64}$/iu.test(key.publicKeyHex) ||
        !/^[0-9a-f]{64}$/iu.test(key.chainCodeHex)
      )
        throw new Error(
          'Hardware wallet pairing must be repaired before continuing'
        );
      if (address) {
        const spendingPath = str_to_path(address.spendingPath);
        if (
          spendingPath.length !== 5 ||
          spendingPath[0] !== 0x8000073c ||
          spendingPath[1] !== 0x80000717 ||
          spendingPath[2] !== 0x80000000 ||
          ![0, 1].includes(spendingPath[3]) ||
          !Number.isInteger(spendingPath[4]) ||
          spendingPath[4] < 0 ||
          spendingPath[4] >= 0x80000000
        )
          throw new Error('Address does not belong to paired account');
        const xpub = key.publicKeyHex + key.chainCodeHex;
        const derive = CachedDeriveXpubFactory(async () =>
          Buffer.from(xpub, 'hex')
        );
        const payment = await derive(spendingPath, xpub);
        const stake = await derive(
          [0x8000073c, 0x80000717, 0x80000000, 2, 0],
          xpub
        );
        const expected = Buffer.concat([
          Buffer.from([hardwareWalletsNetworkConfig.networkId]),
          Buffer.from(blake2b(payment.subarray(0, 32), undefined, 28)),
          Buffer.from(blake2b(stake.subarray(0, 32), undefined, 28)),
        ]);
        if (
          !expected.equals(
            Buffer.from(ledgerUtils.bech32_decodeAddress(address.id))
          )
        )
          throw new Error('Address does not belong to paired wallet');
      }
      await this._setHardwareWalletLocalData({
        walletId,
        data: { device: { ...connection.device, path } },
      });
      if (!address && generation !== this.transactionGeneration) return;
      if (address) {
        if (!this.isAddressVerificationInitiated) return;
        this._proceedWithAddressVerificationAfterConnectingDevice({
          walletId,
          address,
          devicePath: path,
          isTrezor,
        });
      } else if (this.isTransactionInitiated) {
        this._proceedWithTransactionAfterConnectingDevice({
          walletId,
          devicePath: path,
          isTrezor,
          deviceId: this.transportDevice?.deviceId,
        });
      }
    } catch (error) {
      if (!address && generation !== this.transactionGeneration) return;
      if (!address) this.releaseWalletSendLease();
      runInAction('HardwareWalletsStore:: paired operation failed', () => {
        this.hwDeviceStatus = address
          ? HwDeviceStatuses.VERIFYING_ADDRESS_FAILED
          : HwDeviceStatuses.VERIFYING_TRANSACTION_FAILED;
      });
      throw error;
    }
  };

  _identifyAndHandleAssociatedWallet = async ({
    address,
    path,
    expectedWalletId,
  }: IdentifyAndHandleAssociatedWalletArgs) => {
    if (expectedWalletId) {
      await this._resumePairedOperation({
        walletId: expectedWalletId,
        path,
        address,
        isTrezor: this.transportDevice.deviceType === DeviceTypes.TREZOR,
      });
      return;
    }
    const generation = this.pairingGeneration;
    if (!this.isWalletPairingInitiated) return;
    try {
      const extendedPublicKey = await this._requestExtendedPublicKey(
        path,
        expectedWalletId,
        address
      );
      if (generation !== this.pairingGeneration) return;
      const associatedWallet =
        await this._findAssociatedWalletByExtendedPublicKey({
          extendedPublicKey,
        });
      if (generation !== this.pairingGeneration) return;

      if (associatedWallet) {
        await this._storeWalletDataInLocalStorageAndHandleTransactionOrAddressVerificationOrRouting(
          {
            address,
            associatedWallet,
            expectedWalletId,
            extendedPublicKey,
            path,
          }
        );
      } else {
        const deviceId =
          extendedPublicKey.deviceId || this.transportDevice.deviceId;
        logger.debug(
          '[HW-DEBUG] HWStore - I don not have recognized wallet - create new one or reject TX: ',
          {
            deviceId,
          }
        );

        if (this.isTransactionInitiated) {
          // Software Wallet not recognized and TX initiated. Show error
          this._discardConnectedDeviceAndReInitiateTransaction({
            walletId: expectedWalletId,
          });
        } else if (!global.cip30Enabled) {
          await this._createNewWalletForRecognizedPendingDevice({
            extendedPublicKey,
            path,
          });
        } else {
          runInAction('HardwareWalletsStore:: wait for wallet name', () => {
            this.extendedPublicKey = extendedPublicKey;
            this.hwDeviceStatus = HwDeviceStatuses.READY;
          });
        }
      }
    } catch (e) {
      if (generation !== this.pairingGeneration) return;
      await this.resetWalletPairing();
      throw e;
    }
  };

  // Trezor - Shelley only
  @action
  _signTransactionTrezor = async (
    walletId: string,
    deviceId?: string | null | undefined
  ) => {
    const generation = this.transactionGeneration;
    const { coinSelection } = this.txSignRequest;
    runInAction('HardwareWalletsStore:: set Transaction verifying', () => {
      this.hwDeviceStatus = HwDeviceStatuses.VERIFYING_TRANSACTION;
    });
    // @ts-ignore ts-migrate(2554) FIXME: Expected 2 arguments, but got 1.
    logger.debug('[HW-DEBUG] _signTransactionTrezor:: Execute');

    // @TODO - remove once signing delegation transaction will call coins selection
    // This case is covered in coins selection action
    if (!coinSelection) {
      runInAction(
        'HardwareWalletsStore:: set Transaction verifying failed',
        () => {
          this.hwDeviceStatus = HwDeviceStatuses.VERIFYING_TRANSACTION_FAILED;
        }
      );
      throw new Error(`Missing Coins Selection for wallet: ${walletId}`);
    }

    const {
      inputs,
      outputs,
      fee: flatFee,
      certificates,
      withdrawals,
    } = coinSelection;
    logger.debug('[HW-DEBUG] HWStore - sign transaction Trezor: ', {
      walletId,
    });
    const hardwareWalletConnectionData = get(
      this.hardwareWalletsConnectionData,
      walletId
    );
    // Guard against potential null value
    if (!hardwareWalletConnectionData)
      throw new Error('Wallet not paired or Device not connected');
    const publicKeyHex = get(hardwareWalletConnectionData, [
      'extendedPublicKey',
      'publicKeyHex',
    ]);
    const chainCodeHex = get(hardwareWalletConnectionData, [
      'extendedPublicKey',
      'chainCodeHex',
    ]);
    const xpubHex = `${publicKeyHex}${chainCodeHex}`;
    const txInputs = [];
    const txOutputs = [];

    const trezorInputs = map(inputs, (input) => {
      const txInput = toTxInput(input);
      txInputs.push(txInput);
      return toTrezorInput(input);
    });

    const trezorOutputs = [];
    for (const output of outputs) {
      const { address_style: addressStyle } =
        await this.stores.addresses._inspectAddress({
          addressId: output.address,
        });
      const txOutput = toTxOutput(output, addressStyle);
      txOutputs.push(txOutput);
      const ledgerOutput = toTrezorOutput(output);
      trezorOutputs.push(ledgerOutput);
    }

    // Construct certificates
    const txCertificates = [];

    const _certificatesData = map(certificates, async (certificate) => {
      const accountAddress = await this._getRewardAccountAddress(
        walletId,
        certificate.rewardAccountPath
      );

      const txCertificate = toTxCertificate({
        accountAddress,
        pool: certificate.pool,
        // @ts-ignore ts-migrate(2322) FIXME: Type 'number' is not assignable to type 'string'.
        type: CERTIFICATE_TYPE[certificate.certificateType],
        vote: certificate.vote,
      });
      txCertificates.push(txCertificate);
      return toTrezorCertificate(certificate);
    });

    const trezorCertificates = await Promise.all(_certificatesData);

    // Construct Withdrawals
    const _withdrawalsData = map(withdrawals, async (withdrawal) =>
      toTrezorWithdrawal(withdrawal)
    );

    const trezorWithdrawals = await Promise.all(_withdrawalsData);
    let unsignedTxAuxiliaryData = null;
    let trezorAuxiliaryData = null;

    if (this.votingData) {
      const { address, stakeKey, votingKey, nonce } = this.votingData;
      unsignedTxAuxiliaryData = {
        nonce,
        // unique increaseable number e.g. current epoch number or absolute slot number ( identifies unique tx / vote registration )
        rewardDestinationAddress: {
          address,
          stakingPath: [2147485500, 2147485463, 2147483648, 2, 0],
        },
        stakePubKey: stakeKey,
        type: CATALYST_VOTING_REGISTRATION_TYPE,
        votingPubKey: votingKey,
      };
      trezorAuxiliaryData = toTrezorAuxiliaryData({
        address,
        votingKey,
        nonce: nonce.toString(),
      });
    }

    logger.debug('[HW-DEBUG] sign Trezor:: recognizedDevicePath and wallet: ', {
      walletId,
      deviceId,
      isTransactionInitiated: this.isTransactionInitiated,
    });

    if (this.isTransactionInitiated) {
      logger.debug(
        '[HW-DEBUG] HWStore - Transaction Initiated - RESET: ',
        // @ts-ignore ts-migrate(2345) FIXME: Argument of type 'string' is not assignable to par... Remove this comment to see the full error message
        walletId
      );
      runInAction('HardwareWalletsStore:: Initiate transaction', () => {
        this.isTransactionInitiated = false;
        this.unfinishedWalletTxSigning = null;
      });
    }

    const fee = formattedAmountToLovelace(flatFee.toString());
    const ttl = this._getTtl();

    try {
      if (generation !== this.transactionGeneration) return;
      const signedTransaction = await signTransactionTrezorChannel.request({
        inputs: trezorInputs,
        outputs: trezorOutputs,
        fee: fee.toString(),
        ttl: ttl.toString(),
        networkId: hardwareWalletsNetworkConfig.networkId,
        protocolMagic: hardwareWalletsNetworkConfig.protocolMagic,
        certificates: trezorCertificates,
        withdrawals: trezorWithdrawals,
        signingMode: TrezorTransactionSigningMode.ORDINARY_TRANSACTION,
        auxiliaryData: trezorAuxiliaryData,
      });

      if (signedTransaction && !signedTransaction.success) {
        throw signedTransaction.payload;
      }

      // Compatible with old firmwares
      const serializedTx = get(signedTransaction, ['payload', 'serializedTx']);

      const txWithdrawals =
        withdrawals.length > 0 ? toTxWithdrawal(withdrawals) : null;
      // Prepare unsigned transaction structure for serialzation
      let txPartials = {
        txInputs,
        txOutputs,
        fee,
        ttl,
        certificates: txCertificates,
        withdrawals: txWithdrawals,
      };
      let txAuxiliaryData = null;
      const auxiliaryDataSupplement = get(signedTransaction, [
        'payload',
        'auxiliaryDataSupplement',
      ]);

      if (unsignedTxAuxiliaryData && auxiliaryDataSupplement) {
        txPartials = {
          ...txPartials,
          // @ts-ignore ts-migrate(2322) FIXME: Type '{ txAuxiliaryData: any; txAuxiliaryDataHash:... Remove this comment to see the full error message
          txAuxiliaryData: unsignedTxAuxiliaryData,
          txAuxiliaryDataHash: auxiliaryDataSupplement.auxiliaryDataHash,
        };
        txAuxiliaryData = toTxVotingAux(
          unsignedTxAuxiliaryData,
          auxiliaryDataSupplement.catalystSignature
        );
      }

      const txBody = toTxBody(txPartials);
      const witnesses = get(signedTransaction, ['payload', 'witnesses'], []);
      const signedWitnesses = await this._signWitnesses(witnesses, xpubHex);
      const txWitnesses = new Map();

      if (signedWitnesses.length > 0) {
        txWitnesses.set(0, signedWitnesses);
      }

      // Prepare serialized transaction with unsigned data and signed witnesses
      const signedTx = await this._verifyLegacyTransaction(
        walletId,
        DeviceTypes.TREZOR,
        await getTxCBOR(txBody, new Map(), txAuxiliaryData),
        serializedTx || (await getTxCBOR(txBody, txWitnesses, txAuxiliaryData))
      );
      if (generation !== this.transactionGeneration) return;
      runInAction('HardwareWalletsStore:: set Transaction verified', () => {
        this.hwDeviceStatus = HwDeviceStatuses.VERIFYING_TRANSACTION_SUCCEEDED;
        this.signedTx = signedTx;
        this.activeDevicePath = null;
      });
    } catch (error) {
      if (generation !== this.transactionGeneration) return;
      this.releaseWalletSendLease();
      runInAction(
        'HardwareWalletsStore:: set Transaction verifying failed',
        () => {
          this.hwDeviceStatus = HwDeviceStatuses.VERIFYING_TRANSACTION_FAILED;
          this.isTransactionInitiated = false;
        }
      );

      if (error.code === 'Device_CallInProgress') {
        throw new Error('Device is busy - reconnect device and try again');
      } else if (error.code === 'Device_InvalidState') {
        runInAction(
          'HardwareWalletsStore:: Unrecognized wallet (wrong passphrase)',
          () => {
            this.hwDeviceStatus = HwDeviceStatuses.UNRECOGNIZED_WALLET;
          }
        );
      }

      throw error;
    }
  };
  private _verifyLegacyTransaction = (
    walletId: string,
    vendor: 'ledger' | 'trezor',
    unsignedTransaction: string,
    signedTransaction: string
  ) => {
    const { inputs, certificates, withdrawals } =
      this.txSignRequest.coinSelection;
    const paths = [
      ...inputs.map(({ derivationPath }) => derivationPath),
      ...withdrawals.map(({ derivationPath }) => derivationPath),
      ...certificates
        .filter(
          ({ certificateType }) => certificateType !== 'register_reward_account'
        )
        .map(({ rewardAccountPath }) => rewardAccountPath),
    ];
    return verifyHardwareTransactionChannel.request({
      walletId,
      vendor,
      unsignedTransaction,
      signedTransaction,
      signerPaths: paths.map((path) =>
        str_to_path(path.join('/').replace(/H/gu, "'"))
      ),
    });
  };

  _signWitnesses = async (
    witnesses: Array<TrezorWitness | Witness>,
    xpubHex: string
  ) => {
    const signedWitnesses = [];

    for (const witness of witnesses) {
      const signedWitness = await this.ShelleyWitness(witness, xpubHex);
      signedWitnesses.push(signedWitness);
    }

    return signedWitnesses;
  };

  ShelleyWitness = async (
    witness: TrezorWitness | Witness,
    xpubHex: string
  ) => {
    let publicKey;
    let witnessSignatureHex;

    // @ts-ignore ts-migrate(2339) FIXME: Property 'pubKey' does not exist on type 'TrezorWi... Remove this comment to see the full error message
    if (witness.pubKey && witness.signature) {
      // @ts-ignore ts-migrate(2339) FIXME: Property 'pubKey' does not exist on type 'TrezorWi... Remove this comment to see the full error message
      publicKey = Buffer.from(witness.pubKey, 'hex');
      // @ts-ignore ts-migrate(2339) FIXME: Property 'signature' does not exist on type 'Trezo... Remove this comment to see the full error message
      witnessSignatureHex = witness.signature;
      // @ts-ignore ts-migrate(2339) FIXME: Property 'path' does not exist on type 'TrezorWitn... Remove this comment to see the full error message
    } else if (witness.path && witness.witnessSignatureHex) {
      // @ts-ignore ts-migrate(2339) FIXME: Property 'path' does not exist on type 'TrezorWitn... Remove this comment to see the full error message
      const xpub = await deriveXpub(witness.path, xpubHex);
      publicKey = xpub.slice(0, 32);
      // @ts-ignore ts-migrate(2339) FIXME: Property 'witnessSignatureHex' does not exist on t... Remove this comment to see the full error message
      witnessSignatureHex = witness.witnessSignatureHex;
    }

    if (witnessSignatureHex && publicKey) {
      const signature = Buffer.from(witnessSignatureHex, 'hex');
      return toTxWitness(publicKey, signature);
    }

    return null;
  };

  _getRewardAccountAddress = async (walletId: string, path: Array<string>) => {
    const pathParams = getParamsFromPath(path);
    // @ts-ignore ts-migrate(1320) FIXME: Type of 'await' operand must either be a valid pro... Remove this comment to see the full error message
    const publicKey = await this.getPublicKeyRequest.execute({
      walletId,
      role: pathParams.roleIdentity,
      index: pathParams.index,
    });
    const data = {
      stake: publicKey,
    };
    // @ts-ignore ts-migrate(1320) FIXME: Type of 'await' operand must either be a valid pro... Remove this comment to see the full error message
    const constructedAddress = await this.constructAddressRequest.execute({
      data,
    });
    return constructedAddress.address;
  };
  @action
  _signTransactionLedger = async (
    walletId: string,
    devicePath: string | null | undefined
  ) => {
    const generation = this.transactionGeneration;
    runInAction('HardwareWalletsStore:: set Transaction verifying', () => {
      this.hwDeviceStatus = HwDeviceStatuses.VERIFYING_TRANSACTION;
    });
    const { coinSelection } = this.txSignRequest;
    const {
      inputs,
      outputs,
      certificates,
      fee: flatFee,
      withdrawals,
    } = coinSelection;
    logger.debug('[HW-DEBUG] HWStore - sign transaction Ledger: ', {
      walletId,
    });
    const hardwareWalletConnectionData = get(
      this.hardwareWalletsConnectionData,
      walletId
    );
    // Guard against potential null value
    if (!hardwareWalletConnectionData)
      throw new Error('Wallet not paired or Device not connected');
    const publicKeyHex = get(hardwareWalletConnectionData, [
      'extendedPublicKey',
      'publicKeyHex',
    ]);
    const chainCodeHex = get(hardwareWalletConnectionData, [
      'extendedPublicKey',
      'chainCodeHex',
    ]);
    const xpubHex = `${publicKeyHex}${chainCodeHex}`;
    const txInputs = [];
    const txOutputs = [];
    const txCertificates = [];
    const txWithdrawals =
      withdrawals.length > 0 ? toTxWithdrawal(withdrawals) : null;

    const ledgerInputs = map(inputs, (input) => {
      const txInput = toTxInput(input);
      txInputs.push(txInput);
      return toLedgerInput(input);
    });

    const ledgerOutputs = [];
    for (const output of outputs) {
      const { address_style: addressStyle } =
        await this.stores.addresses._inspectAddress({
          addressId: output.address,
        });
      const txOutput = toTxOutput(output, addressStyle);
      txOutputs.push(txOutput);
      const ledgerOutput = toLedgerOutput(output, addressStyle);
      ledgerOutputs.push(ledgerOutput);
    }

    const _certificatesData = map(certificates, async (certificate) => {
      const accountAddress = await this._getRewardAccountAddress(
        walletId,
        certificate.rewardAccountPath
      );
      const txCertificate = toTxCertificate({
        accountAddress,
        pool: certificate.pool,
        // @ts-ignore ts-migrate(2322) FIXME: Type 'number' is not assignable to type 'string'.
        type: CERTIFICATE_TYPE[certificate.certificateType],
        vote: certificate.vote,
      });
      txCertificates.push(txCertificate);
      return toLedgerCertificate(certificate);
    });
    const ledgerCertificates = await Promise.all(_certificatesData);

    const _withdrawalsData = map(withdrawals, async (withdrawal) =>
      toLedgerWithdrawal(withdrawal)
    );
    const ledgerWithdrawals = await Promise.all(_withdrawalsData);
    const fee = formattedAmountToLovelace(flatFee.toString());
    const ttl = this._getTtl();

    let unsignedTxAuxiliaryData = null;

    if (this.votingData) {
      const { address, stakeKey, votingKey, nonce } = this.votingData;
      unsignedTxAuxiliaryData = {
        nonce,
        // unique increasable number e.g. current epoch number or absolute slot number ( identifies unique tx / vote registration )
        rewardDestinationAddress: {
          address,
          stakingPath: [2147485500, 2147485463, 2147483648, 2, 0],
        },
        stakePubKey: stakeKey,
        type: CATALYST_VOTING_REGISTRATION_TYPE,
        votingPubKey: votingKey,
      };
    }

    const ledgerAuxiliaryData = unsignedTxAuxiliaryData
      ? toLedgerAuxiliaryData(unsignedTxAuxiliaryData)
      : null;

    try {
      if (generation !== this.transactionGeneration) return;
      const signedTransaction = await signTransactionLedgerChannel.request({
        inputs: ledgerInputs,
        outputs: ledgerOutputs,
        fee: fee.toString(),
        ttl: ttl.toString(),
        validityIntervalStartStr: null,
        networkId: hardwareWalletsNetworkConfig.networkId,
        protocolMagic: hardwareWalletsNetworkConfig.protocolMagic,
        // @ts-ignore ts-migrate(2322) FIXME: Type '{ type: number; params: { stakeCredential: {... Remove this comment to see the full error message
        certificates: ledgerCertificates,
        // @ts-ignore ts-migrate(2322) FIXME: Type '{ stakeCredential: { type: StakeCredentialPa... Remove this comment to see the full error message
        withdrawals: ledgerWithdrawals,
        signingMode: TransactionSigningMode.ORDINARY_TRANSACTION,
        additionalWitnessPaths: [],
        auxiliaryData: ledgerAuxiliaryData,
        devicePath,
      });

      // Prepare unsigned transaction structure for serialzation
      let txPartials = {
        txInputs,
        txOutputs,
        fee,
        ttl,
        certificates: txCertificates,
        withdrawals: txWithdrawals,
      };
      let txAuxiliaryData = null;

      if (
        unsignedTxAuxiliaryData &&
        signedTransaction &&
        signedTransaction.auxiliaryDataSupplement
      ) {
        txPartials = {
          ...txPartials,
          // @ts-ignore ts-migrate(2322) FIXME: Type '{ txAuxiliaryData: any; txAuxiliaryDataHash:... Remove this comment to see the full error message
          txAuxiliaryData: unsignedTxAuxiliaryData,
          txAuxiliaryDataHash:
            signedTransaction.auxiliaryDataSupplement.auxiliaryDataHashHex,
        };
        txAuxiliaryData = toTxVotingAux(
          unsignedTxAuxiliaryData,
          signedTransaction.auxiliaryDataSupplement
            .cip36VoteRegistrationSignatureHex
        );
      }

      const txBody = toTxBody(txPartials);
      const witnesses = get(signedTransaction, 'witnesses', []);
      const signedWitnesses = await this._signWitnesses(witnesses, xpubHex);
      const txWitnesses = new Map();

      if (signedWitnesses.length > 0) {
        txWitnesses.set(0, signedWitnesses);
      }

      // Prepare serialized transaction with unsigned data and signed witnesses
      const signedTx = await this._verifyLegacyTransaction(
        walletId,
        DeviceTypes.LEDGER,
        await getTxCBOR(txBody, new Map(), txAuxiliaryData),
        await getTxCBOR(txBody, txWitnesses, txAuxiliaryData)
      );
      if (generation !== this.transactionGeneration) return;
      runInAction('HardwareWalletsStore:: set Transaction verified', () => {
        this.hwDeviceStatus = HwDeviceStatuses.VERIFYING_TRANSACTION_SUCCEEDED;
        this.signedTx = signedTx;
        this.activeDevicePath = null;
      });
    } catch (error) {
      if (generation !== this.transactionGeneration) return;
      this.releaseWalletSendLease();
      logger.info('[HW-DEBUG] HWStore:: sign Transaction Ledger', { error });
      runInAction(
        'HardwareWalletsStore:: set Transaction verifying failed',
        () => {
          this.hwDeviceStatus = HwDeviceStatuses.VERIFYING_TRANSACTION_FAILED;
        }
      );
      throw error;
    }
  };
  createVotingTransaction = () => {
    let cancelled = false;
    const owner: VotingTransactionOwner = {
      invalidate: () => {
        cancelled = true;
      },
      cancel: () => {
        cancelled = true;
        if (this.votingTransactionOwner !== owner) return;
        // Trezor cancellation is device-global, unlike the wallet send lock.
        let cancelDeviceAction = true;
        for (const signer of this.exactSigners) {
          if (signer.vendor === DeviceTypes.TREZOR && signer.owner !== owner) {
            cancelDeviceAction = false;
            break;
          }
        }
        this._resetTransaction({ cancelDeviceAction });
      },
    };
    return {
      cancel: owner.cancel,
      initiate: async ({
        walletId,
        coinSelection,
        votingData,
      }: {
        walletId: string;
        coinSelection: CoinSelectionsResponse;
        votingData: VotingDataType;
      }): Promise<void> => {
        if (cancelled) return;
        const lease =
          await this.stores.transactions.acquireWalletSendLock(walletId);
        if (cancelled) {
          lease.release();
          return;
        }
        // Acquiring a wallet lock does not confer ownership of another
        // wallet's native approval or the shared legacy device workflow.
        if (
          this.walletSendLease ||
          this.nativePaymentOwner ||
          this.isTransactionInitiated ||
          this.exactSigners.size > 0
        ) {
          lease.release();
          throw new GenericApiError();
        }
        this.walletSendLease = lease;
        this.votingTransactionOwner = owner;
        try {
          let selection = coinSelection;
          if (!global.cip30Enabled) {
            const { paymentRequest } = selection;
            if (!paymentRequest || paymentRequest.walletId !== walletId)
              throw new Error('Hardware payment request does not match wallet');
            selection = await this.selectCoins(paymentRequest);
            if (cancelled) return;
          }
          this.setTxSignRequest(selection);
          await this.initiateTransaction({ walletId, votingData });
        } catch (error) {
          if (cancelled) return;
          owner.cancel();
          throw error;
        }
      },
    };
  };

  initiateTransaction = async (params: {
    walletId: string | null | undefined;
    votingData?: VotingDataType;
  }) => {
    const { walletId } = params;
    const generation = this.transactionGeneration;
    try {
      if (!global.cip30Enabled && walletId && !this.walletSendLease) {
        const paymentRequest = this.txSignRequest.paymentRequest;
        if (!paymentRequest)
          throw new Error('Hardware payment request is unavailable');
        if (paymentRequest.walletId !== walletId)
          throw new Error('Hardware payment wallet changed');
        if (!(await this.acquireWalletSendLease(walletId, generation))) return;
        const coinSelection = await this.selectCoins(paymentRequest);
        if (generation !== this.transactionGeneration) return;
        this.updateTxSignRequest(coinSelection);
      }
      await this.initiateDeviceTransaction(params, generation);
    } catch (error) {
      if (generation !== this.transactionGeneration) return;
      this.releaseWalletSendLease();
      throw error;
    }
  };

  private initiateDeviceTransaction = async (
    params: {
      walletId: string | null | undefined;
      votingData?: VotingDataType;
    },
    generation: number
  ) => {
    const { walletId, votingData } = params;
    runInAction('HardwareWalletsStore:: Initiate Transaction', () => {
      this.isTransactionInitiated = true;
      this.hwDeviceStatus = HwDeviceStatuses.CONNECTING;
      this.activeDelegationWalletId = walletId;
      this.votingData = votingData || null;
      this.activeVotingWalletId = walletId;
    });
    const hardwareWalletConnectionData = get(
      this.hardwareWalletsConnectionData,
      walletId
    );
    logger.debug('[HW-DEBUG] HWStore - initiateTransaction: ', {
      walletId,
    });
    // Guard against potential null value
    if (!hardwareWalletConnectionData)
      throw new Error('Wallet not paired or Device not connected');
    const { device, id } = hardwareWalletConnectionData;
    const disconnected = !this.isHardwareWalletConnected(walletId);
    const { deviceType } = device;
    let devicePath =
      this.getConnectedHardwareWalletDevice(
        device,
        hardwareWalletConnectionData.path
      )?.path || device.path;

    if (disconnected || deviceType === DeviceTypes.LEDGER) {
      logger.debug('[HW-DEBUG] HWStore - initiateTransaction - OPEN TRANSPORT');

      // Wait for connection to be established and continue to signing process
      try {
        let transportDevice;

        if (
          hardwareWalletConnectionData.device.deviceType === DeviceTypes.TREZOR
        ) {
          // Do I have unpaired Trezor devices
          const lastUnpairedDevice = this.getLastUnpairedDevice();

          if (lastUnpairedDevice) {
            // @ts-ignore ts-migrate(2554) FIXME: Expected 2 arguments, but got 1.
            logger.debug('[HW-DEBUG] I HAVE UNPAIRED');
            transportDevice = lastUnpairedDevice;
          } else {
            // @ts-ignore ts-migrate(2554) FIXME: Expected 2 arguments, but got 1.
            logger.debug('[HW-DEBUG] CHECK FOR NEXT device');
            transportDevice = await getHardwareWalletTransportChannel.request({
              devicePath: null,
              isTrezor: true,
            });
          }

          // @ts-ignore ts-migrate(2554) FIXME: Expected 2 arguments, but got 1.
          logger.debug('[HW-DEBUG] INITIATE tx - I have transport');
        } else {
          logger.info('[HW-DEBUG] HW STORE OPEN CONNECTED LEDGER DEVICE');
          transportDevice = await getHardwareWalletTransportChannel.request({
            devicePath,
            isTrezor: false,
          });
        }
        if (generation !== this.transactionGeneration) return;

        if (!transportDevice) {
          // @ts-ignore ts-migrate(2554) FIXME: Expected 2 arguments, but got 1.
          logger.debug('[HW-DEBUG] No new devices recognized for tx signing');
          throw new Error('Signing device not recognized!');
        }

        devicePath = transportDevice.path;
      } catch (e) {
        if (generation !== this.transactionGeneration) return;
        logger.debug(
          '[HW-DEBUG] HWStore - initiateTransaction - OPEN TRANSPORT - ERROR'
        );
        runInAction('HardwareWalletsStore:: Initiate transaction', () => {
          this.isTransactionInitiated = false;
          this.hwDeviceStatus = HwDeviceStatuses.VERIFYING_TRANSACTION_FAILED;
        });
        throw e;
      }
    }

    runInAction(
      'HardwareWalletsStore:: Set active device path for Transaction send',
      () => {
        this.activeDevicePath = devicePath;
      }
    );

    // Add more cases / edge cases if needed
    if (deviceType === DeviceTypes.TREZOR && walletId) {
      logger.debug('[HW-DEBUG] Sign Trezor: ', {
        id,
      });
      const transportDevice = await this.establishHardwareWalletConnection();
      if (generation !== this.transactionGeneration) return;

      if (transportDevice) {
        logger.debug('[HW-DEBUG] HWStore - Set transport device 4', {
          transportDevice: toJS(transportDevice),
        });
        runInAction(
          'HardwareWalletsStore:: Set transport device for tx init',
          () => {
            this.transportDevice = transportDevice;
          }
        );

        await this._resumePairedOperation({
          walletId,
          path: transportDevice.path,
          isTrezor: true,
        });
      }
    } else {
      logger.debug(
        '[HW-DEBUG] HWStore - getCardanoAdaApp - from  initiateTransaction',
        {
          devicePath,
        }
      );

      if (walletId) {
        this.stopCardanoAdaAppFetchPoller();
        this.useCardanoAppInterval(devicePath, walletId);
      }
    }
  };
  _resetTransaction = async (
    params:
      | {
          cancelDeviceAction: boolean;
        }
      | null
      | undefined
  ) => {
    this._resetTxSignRequestData();
    if (isHardwareWalletSupportEnabled) {
      // @ts-ignore ts-migrate(2554) FIXME: Expected 2 arguments, but got 1.
      logger.debug('[HW-DEBUG] RESET TX');
      runInAction('HardwareWalletsStore:: Reset initiated transaction', () => {
        this.isTransactionInitiated = false;
      });
      this.stopCardanoAdaAppFetchPoller();
      const cancelDeviceAction = get(params, 'cancelDeviceAction', false);

      if (cancelDeviceAction) {
        resetTrezorActionChannel.request();
      }

      this.sendMoneyRequest.reset();
      this.selectCoinsRequest.reset();
      // @ts-ignore ts-migrate(2554) FIXME: Expected 2 arguments, but got 1.
      logger.debug('[HW-DEBUG] unfinishedWalletTxSigning UNSET');
      runInAction('HardwareWalletsStore:: reset Transaction verifying', () => {
        this.hwDeviceStatus = HwDeviceStatuses.READY;
        this.signedTx = null;
        this.activeDevicePath = null;
        this.unfinishedWalletTxSigning = null;
        this.activeDelegationWalletId = null;
        this.activeVotingWalletId = null;
        this.votingData = null;
      });
    }
    this.releaseWalletSendLease();
  };
  @action
  _changeHardwareWalletConnectionStatus = async (
    params: HardwareWalletConnectionRequest
  ) => {
    const {
      disconnected,
      deviceType,
      deviceId,
      deviceModel,
      deviceName,
      path,
      error,
      eventType,
      product,
    } = params;
    logger.debug('[HW-DEBUG] HWStore - CHANGE status: ', {
      params,
    });
    if (deviceType === DeviceTypes.LEDGER && path)
      this.ledgerAppVersions.delete(path);

    if (deviceType === DeviceTypes.TREZOR && path) {
      const previous = this.connectedHardwareWalletsDevices.get(path);
      // Routine getFeatures events replace the payload without changing the
      // physical connection. Invalidate only a disconnect or device change.
      if (
        disconnected ||
        !previous ||
        previous.deviceType !== deviceType ||
        previous.deviceId !== deviceId ||
        previous.deviceModel !== deviceModel
      )
        this.trezorConnectionGenerations.set(
          path,
          (this.trezorConnectionGenerations.get(path) || 0) + 1
        );
    }

    if (disconnected) {
      logger.debug(
        '[HW-DEBUG] HWStore - CHANGE status::in-memory-path::removing path from memory ',
        {
          path,
        }
      );
      this.connectedHardwareWalletsDevices.delete(path);
    } else {
      logger.debug(
        '[HW-DEBUG] HWStore - CHANGE status::in-memory-path::adding path to memory ',
        {
          path,
        }
      );
      this.connectedHardwareWalletsDevices.set(path, {
        product,
        path,
        disconnected,
        deviceId,
        deviceModel,
        deviceName,
        deviceType,
      } as LedgerDevicePayload | TrezorDevicePayload);
    }

    // Handle Trezor Bridge instance checker
    if (error && deviceType === DeviceTypes.TREZOR) {
      if (
        error.payload &&
        error.payload &&
        error.payload.code === 'ECONNREFUSED'
      ) {
        runInAction(
          'HardwareWalletsStore:: Mark Trezor Bridge as not installed',
          () => {
            this.isTrezorBridgeInstalled = false;
          }
        );
      }

      return;
    }

    // Unset Trezor Bridge instance checker
    if (deviceType === DeviceTypes.TREZOR && !this.isTrezorBridgeInstalled) {
      runInAction(
        'HardwareWalletsStore:: Mark Trezor Bridge as installed',
        () => {
          this.isTrezorBridgeInstalled = true;
        }
      );
    }

    const { hardwareWalletsConnectionData, hardwareWalletDevices } = this;
    // Add new recognized device - not connected to software wallet
    // Or update recognized device while paired with existing software wallet
    const recognizedPairedHardwareWallet = find(
      hardwareWalletsConnectionData,
      (
        connection // We can not be sure that Ledger is right Wallet device because we don't have device ID at this point
      ) =>
        deviceType === DeviceTypes.TREZOR &&
        deviceId &&
        connection.device.deviceId === deviceId
    );

    if (disconnected && deviceType === DeviceTypes.LEDGER) {
      // Remove all stored Ledger instances from LC - both pending and paired (with software Wallets)
      // @ts-ignore ts-migrate(2554) FIXME: Expected 2 arguments, but got 1.
      logger.debug('[HW-DEBUG] HWStore - device disconnected', {
        hardwareWalletDevices: toJS(hardwareWalletDevices),
        path,
      });
      const recognizedLedgerDevice = find(
        hardwareWalletDevices,
        // @ts-ignore ts-migrate(2339) FIXME: Property 'path' does not exist on type 'HardwareWa... Remove this comment to see the full error message
        (hardwareWalletDevice) => hardwareWalletDevice.path === path
      );

      if (recognizedLedgerDevice) {
        logger.debug('[HW-DEBUG] HWStore - Remove Device from LC', {
          recognizedLedgerDevice: toJS(recognizedLedgerDevice),
        });
        await this._unsetHardwareWalletDevice({
          deviceId: recognizedLedgerDevice.id,
        });
      }
    }

    // Set Pending Ledger or Trezor device with ID
    let pendingId;

    if (
      deviceId ||
      (deviceType === DeviceTypes.LEDGER &&
        (!disconnected || recognizedPairedHardwareWallet))
    ) {
      pendingId =
        deviceType === DeviceTypes.LEDGER && recognizedPairedHardwareWallet
          ? recognizedPairedHardwareWallet.device.deviceId
          : new Date().valueOf();
      logger.debug('[HW-DEBUG] HWStore - SET DEVICE DATA: ', {
        deviceId,
        pendingId,
        disconnected,
      });

      if (deviceId || pendingId) {
        await this._setHardwareWalletDevice({
          deviceId: deviceId || pendingId.toString(),
          // device ID or timestamp (for pending devices without ID) - ledger Only
          data: {
            deviceType,
            deviceModel,
            deviceName,
            path,
            // paired: (recognizedPairedHardwareWallet && deviceType === DeviceTypes.LEDGER)
            //   ? recognizedPairedHardwareWallet.id
            //   : null, // Always reset pairing indication on Trezor to force re-connect and set if exist for Ledger
            paired: null,
            // Always reset pairing indication to force re-connect
            // @ts-ignore ts-migrate(2322) FIXME: Type '{ deviceType: DeviceType; deviceModel: strin... Remove this comment to see the full error message
            isPending: !deviceId && !recognizedPairedHardwareWallet,
          },
        });
      }
    }

    await this._refreshHardwareWalletsLocalData();
    await this._refreshHardwareWalletDevices();

    // Start connection establishing process if devices listener flag is UP
    logger.debug('[HW-DEBUG] HWStore - establish connection guard: ', {
      isListeningForDevice: this.isListeningForDevice,
    });

    if (
      this.isListeningForDevice &&
      !disconnected &&
      (!eventType || eventType === DeviceEvents.CONNECT)
    ) {
      runInAction('HardwareWalletsStore:: remove device listener', () => {
        this.isListeningForDevice = false;
      });

      if (deviceType === DeviceTypes.LEDGER) {
        // To Force Ledger with manual parameters because ID is not available and device not stored to LC
        logger.debug(
          '[HW-DEBUG] HWStore - CALL establish connection with pendingID: ',
          pendingId
        );
        this.establishHardwareWalletConnection();
      } else {
        this.establishHardwareWalletConnection();
      }
    }

    // Case that allows us to re-trigger tx send process multiple times if device doesn't match sender wallet
    if (
      this.unfinishedWalletTxSigning &&
      !disconnected &&
      eventType === DeviceEvents.CONNECT
    ) {
      logger.debug(
        '[HW-DEBUG] CHANGE STATUS to: ',
        // @ts-ignore ts-migrate(2345) FIXME: Argument of type 'string' is not assignable to par... Remove this comment to see the full error message
        HwDeviceStatuses.CONNECTING
      );
      runInAction('HardwareWalletsStore:: Change status to Connecting', () => {
        this.hwDeviceStatus = HwDeviceStatuses.CONNECTING;
      });
      logger.debug(
        '[HW-DEBUG] HWStore - Reinitialize TX signing: ',
        // @ts-ignore ts-migrate(2345) FIXME: Argument of type 'string' is not assignable to par... Remove this comment to see the full error message
        this.unfinishedWalletTxSigning
      );
      this.initiateTransaction({
        walletId: this.unfinishedWalletTxSigning,
      });
    }

    // Case that allows us to re-trigger address verification process multiple times if fails
    if (
      this.unfinishedWalletAddressVerification &&
      !disconnected &&
      (!eventType || eventType === DeviceEvents.CONNECT)
    ) {
      logger.debug(
        '[HW-DEBUG] CHANGE STATUS to: ',
        // @ts-ignore ts-migrate(2345) FIXME: Argument of type 'string' is not assignable to par... Remove this comment to see the full error message
        HwDeviceStatuses.CONNECTING
      );
      runInAction('HardwareWalletsStore:: Change status to Connecting', () => {
        this.hwDeviceStatus = HwDeviceStatuses.CONNECTING;
      });
      logger.debug(
        '[HW-DEBUG] HWStore - Reinitialize Address Verification process: ',
        toJS(this.unfinishedWalletAddressVerification)
      );
      // It is not possible to pass null value that FLOW marks as error (FlowFixMe used)
      this.initiateAddressVerification(
        // @ts-ignore
        this.unfinishedWalletAddressVerification,
        path
      );
    }
  };

  getLastUnpairedDevice = ():
    | HardwareWalletLocalData
    | UnpairedHardwareWalletData =>
    last(
      sortBy(
        filter(
          Object.entries(this.hardwareWalletDevices).map(([key, value]) => {
            const live = this.getConnectedHardwareWalletDevice(
              value as unknown as TransportDevice
            );
            return {
              ...value,
              id: key,
              path: live?.path || value.path,
            };
          }),
          (hardwareWalletDevice) =>
            // @ts-ignore ts-migrate(2339) FIXME: Property 'paired' does not exist on type 'Hardware... Remove this comment to see the full error message
            !hardwareWalletDevice.paired &&
            !!this.getConnectedHardwareWalletDevice(
              hardwareWalletDevice as unknown as TransportDevice
            )
        ),
        ['id']
      )
    );

  cleanUpPendingDevices = async () => {
    const transformedData: Array<{
      id: string;
      isPending: boolean;
    }> = Object.entries(this.hardwareWalletDevices).map(([key, value]) => ({
      // @ts-ignore ts-migrate(2339) FIXME: Property 'paired' does not exist on type 'Hardware... Remove this comment to see the full error message
      isPending: value.isPending,
      id: key,
    }));

    const pendingHardwareWalletsIds = transformedData
      .filter(({ isPending }) => isPending)
      .map(({ id }) => id);

    logger.debug('[HW-DEBUG] HWStore - cleanUpPendingDevices - cleanup ids: ', {
      pendingHardwareWalletsIds,
    });

    const unsetHardwareWalletDeviceRequests = pendingHardwareWalletsIds.map(
      (id) =>
        this._unsetHardwareWalletDevice({
          deviceId: id,
        })
    );

    return Promise.all(unsetHardwareWalletDeviceRequests);
  };

  @action
  resetInitializedConnection = async (
    params:
      | {
          cancelDeviceAction: boolean;
        }
      | null
      | undefined
  ) => {
    this.pairingGeneration += 1;
    const cancelDeviceAction = get(params, 'cancelDeviceAction', false);

    if (cancelDeviceAction) {
      resetTrezorActionChannel.request();
    }

    this.stopCardanoAdaAppFetchPoller();
    this.stores.wallets.createHardwareWalletRequest.reset();
    this.hwDeviceStatus = HwDeviceStatuses.CONNECTING;
    this.extendedPublicKey = null;
    // @ts-ignore ts-migrate(2740) FIXME: Type '{}' is missing the following properties from... Remove this comment to see the full error message
    this.transportDevice = {};
    this.isListeningForDevice = false;
    this.isExportKeyAborted = false;
  };
  @action
  resetInitializedAddressVerification = async (
    params:
      | {
          cancelDeviceAction: boolean;
        }
      | null
      | undefined
  ) => {
    const cancelDeviceAction = get(params, 'cancelDeviceAction', false);

    if (cancelDeviceAction) {
      resetTrezorActionChannel.request();
    }

    this.stopCardanoAdaAppFetchPoller();
    this.hwDeviceStatus = HwDeviceStatuses.CONNECTING;
    // @ts-ignore ts-migrate(2740) FIXME: Type '{}' is missing the following properties from... Remove this comment to see the full error message
    this.transportDevice = {};
    this.isListeningForDevice = false;
    this.isAddressVerificationInitiated = false;
    this.unfinishedWalletAddressVerification = null;
    this.isAddressDerived = false;
    this.isAddressChecked = false;
    this.isAddressCorrect = null;
    // @ts-ignore ts-migrate(2739) FIXME: Type '{}' is missing the following properties from... Remove this comment to see the full error message
    this.tempAddressToVerify = {};
    this.isExportKeyAborted = false;
    this.activeDevicePath = null;
  };
  @action
  _refreshHardwareWalletsLocalData = async () => {
    // @ts-ignore ts-migrate(1320) FIXME: Type of 'await' operand must either be a valid pro... Remove this comment to see the full error message
    await this.hardwareWalletsLocalDataRequest.execute();
  };
  @action
  _refreshHardwareWalletDevices = async () => {
    // @ts-ignore ts-migrate(1320) FIXME: Type of 'await' operand must either be a valid pro... Remove this comment to see the full error message
    await this.hardwareWalletDevicesRequest.execute();
  };

  @computed
  get hardwareWalletsConnectionData(): HardwareWalletsLocalData {
    return this.hardwareWalletsLocalDataRequest.result;
  }

  @computed
  get hardwareWalletDevices(): HardwareWalletsLocalData {
    return this.hardwareWalletDevicesRequest.result;
  }

  checkIsTrezorByWalletId = (walletId: string): boolean => {
    const hardwareWalletConnectionData = find(
      this.hardwareWalletsConnectionData,
      (connectionData) => connectionData.id === walletId
    );
    return (
      hardwareWalletConnectionData &&
      hardwareWalletConnectionData.device.deviceType === DeviceTypes.TREZOR
    );
  };
  _resetTxSignRequestData = () => {
    this.votingTransactionOwner?.invalidate();
    this.votingTransactionOwner = undefined;
    this.transactionGeneration += 1;
    this.nativePaymentOwner?.abort();
    this.nativePaymentOwner = undefined;
    this.signedExactPayment = undefined;
    this.releaseWalletSendLease();
    this.selectCoinsRequest.reset();
    // @ts-ignore ts-migrate(2741) FIXME: Property 'coinSelection' is missing in type '{}' b... Remove this comment to see the full error message
    this.txSignRequest = {};
  };
  _deviceType = (deviceModel: LedgerModel | TrezorModel) => {
    let type;

    switch (deviceModel) {
      case DeviceModels.LEDGER_NANO_S:
        type = DeviceTypes.LEDGER;
        break;

      case DeviceModels.LEDGER_NANO_S_PLUS:
        type = DeviceTypes.LEDGER;
        break;

      case DeviceModels.LEDGER_NANO_X:
        type = DeviceTypes.LEDGER;
        break;

      case DeviceModels.LEDGER_FLEX:
        type = DeviceTypes.LEDGER;
        break;

      case DeviceModels.TREZOR_ONE:
        type = DeviceTypes.TREZOR;
        break;

      case DeviceModels.TREZOR_T:
        type = DeviceTypes.TREZOR;
        break;

      default:
        type = null;
    }

    return type;
  };
  _getTtl = (): number => {
    const { absoluteSlotNumber } = this.stores.networkStatus;
    const ttl = absoluteSlotNumber + TIME_TO_LIVE;
    return ttl;
  };
  _getAbsoluteSlotNumber = (): number => {
    const { absoluteSlotNumber } = this.stores.networkStatus;
    return absoluteSlotNumber;
  };
  _getHardwareWalletDeviceInfoByWalletId = (
    walletId: string
  ): HardwareWalletLocalData => {
    return find(
      this.hardwareWalletsConnectionData,
      (connectionData) => connectionData.id === walletId
    );
  };
  _setHardwareWalletLocalData = async ({
    walletId,
    data,
  }: SetHardwareWalletLocalDataRequestType) => {
    logger.debug(
      '[HW-DEBUG] HWStore - CALL SET - _setHardwareWalletLocalData METHOD: ',
      // @ts-ignore ts-migrate(2345) FIXME: Argument of type 'string' is not assignable to par... Remove this comment to see the full error message
      walletId
    );

    if (walletId) {
      // @ts-ignore ts-migrate(1320) FIXME: Type of 'await' operand must either be a valid pro... Remove this comment to see the full error message
      await this.setHardwareWalletLocalDataRequest.execute(walletId, data);

      await this._refreshHardwareWalletsLocalData();

      this.stores.wallets.refreshWalletsData();
    }
  };
  _unsetHardwareWalletLocalData = async ({
    walletId,
  }: {
    walletId: string;
  }) => {
    // @ts-ignore ts-migrate(2554) FIXME: Expected 2 arguments, but got 1.
    logger.debug('[HW-DEBUG] HWStore - _unsetHardwareWalletLocalData');
    // @ts-ignore ts-migrate(1320) FIXME: Type of 'await' operand must either be a valid pro... Remove this comment to see the full error message
    await this.unsetHardwareWalletLocalDataRequest.execute(walletId);
    const pairedDevice = find(
      this.hardwareWalletDevices,
      // @ts-ignore ts-migrate(2339) FIXME: Property 'paired' does not exist on type 'Hardware... Remove this comment to see the full error message
      (recognizedDevice) => recognizedDevice.paired === walletId
    );

    // Unset device <-> wallet paired parameter
    if (pairedDevice) {
      this._setHardwareWalletDevice({
        deviceId: pairedDevice.id,
        data: {
          paired: null,
        },
      });

      this._refreshHardwareWalletDevices();
    }

    this._refreshHardwareWalletsLocalData();

    this.stores.wallets.refreshWalletsData();
  };
  _setHardwareWalletDevice = async ({
    deviceId,
    data,
  }: SetHardwareWalletDeviceRequestType) => {
    // @ts-ignore ts-migrate(1320) FIXME: Type of 'await' operand must either be a valid pro... Remove this comment to see the full error message
    await this.setHardwareWalletDeviceRequest.execute(deviceId, data);

    this._refreshHardwareWalletDevices();
  };
  _unsetHardwareWalletDevice = async ({
    deviceId,
  }: {
    deviceId?: string | null | undefined;
  }) => {
    if (deviceId) {
      // @ts-ignore ts-migrate(1320) FIXME: Type of 'await' operand must either be a valid pro... Remove this comment to see the full error message
      await this.unsetHardwareWalletDeviceRequest.execute(deviceId);
    } else {
      // @ts-ignore ts-migrate(1320) FIXME: Type of 'await' operand must either be a valid pro... Remove this comment to see the full error message
      await this.unsetHardwareWalletLocalDataAllRequest.execute();
    }

    this._refreshHardwareWalletDevices();
  };
  // For testing / development ONLY
  _resetHardwareWallets = async () => {
    if (isDev) {
      await Promise.all(
        this.stores.wallets.all.map(async (wallet) => {
          if (wallet.isHardwareWallet) {
            return this.stores.wallets._deleteWallet({
              walletId: wallet.id,
              isLegacy: wallet.isLegacy,
            });
          }

          return null;
        })
      );
      // @ts-ignore ts-migrate(1320) FIXME: Type of 'await' operand must either be a valid pro... Remove this comment to see the full error message
      await this.unsetHardwareWalletDevicesAllRequest.execute();
      // @ts-ignore ts-migrate(1320) FIXME: Type of 'await' operand must either be a valid pro... Remove this comment to see the full error message
      await this.unsetHardwareWalletLocalDataAllRequest.execute();
      await this._refreshHardwareWalletsLocalData();
      await this._refreshHardwareWalletDevices();
    }
  };

  stopCardanoAdaAppFetchPoller = () => {
    logger.info('[HW-DEBUG] HWStore - STOP Ada App poller');

    if (this.cardanoAdaAppPoller) {
      this.cardanoAdaAppPoller.stop();
      this.cardanoAdaAppPoller = null;
    }
  };
}
