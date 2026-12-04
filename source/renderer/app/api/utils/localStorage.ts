/* eslint-disable consistent-return */
import { get, includes, omit, without } from 'lodash';
import { v4 as uuidv4 } from 'uuid';
import { toJS } from '../../../../common/utils/helper';
import { electronStoreConversation } from '../../ipc/electronStoreConversation';
import type { WalletMigrationStatus } from '../../stores/WalletMigrationStore';
import type { ListViewPreferences } from '../../types/listViewTypes';
import { WalletMigrationStatuses } from '../../stores/WalletMigrationStore';
import {
  STORAGE_KEYS as keys,
  STORAGE_TYPES as types,
} from '../../../../common/config/electron-store.config';
import type { NewsTimestamp } from '../news/types';
import type {
  TransportDevice,
  HardwareWalletExtendedPublicKeyResponse,
} from '../../../../common/types/hardware-wallets.types';
import type {
  StorageKey,
  SubmissionTransactionRecord,
  SubmissionTransactionsData,
} from '../../../../common/types/electron-store.types';
import type { Currency, DeprecatedCurrency } from '../../types/currencyTypes';
import {
  CURRENCY_DEFAULT_SELECTED,
  CURRENCY_IS_ACTIVE_BY_DEFAULT,
} from '../../config/currencyConfig';
import {
  AssetLocalData,
  HardwareWalletDevicesType,
  HardwareWalletLocalData,
  HardwareWalletsLocalData,
  UnpairedHardwareWalletData,
  WalletLocalData,
} from '../../types/localDataTypes';
import { AnalyticsAcceptanceStatus } from '../../analytics';

export type SetHardwareWalletLocalDataRequestType = {
  walletId: string;
  data: {
    device?: TransportDevice;
    extendedPublicKey?: HardwareWalletExtendedPublicKeyResponse;
  };
};
export type SetHardwareWalletDeviceRequestType = {
  deviceId: string | null | undefined;
  // @TODO - mark as mandatory parameter once Ledger improver
  data: UnpairedHardwareWalletData;
};

const SUBMISSION_RECORD_LIMIT = 100;
const hardwareMetadataOnly = <T extends object>(value: T): T => {
  const cleaned = omit(value, 'disconnected') as T;
  const device = get(value, 'device');
  if (device && typeof device === 'object')
    Object.assign(cleaned, { device: omit(device, 'disconnected') });
  return cleaned;
};
const SUBMISSION_ASSET_LIMIT = 1000;
const submissionStates: Record<string, true> = {
  pending: true,
  in_ledger: true,
  expired: true,
  failed: true,
  'submission-unknown': true,
};
const decimal = /^-?(?:0|[1-9]\d*)(?:\.\d+)?$/u;
const integer = /^-?(?:0|[1-9]\d*)$/u;
const ownKeysAreAllowed = (value: Record<string, unknown>, allowed: string[]) =>
  Object.keys(value).every((key) => allowed.includes(key));
const text = (value: unknown, maximum: number): value is string =>
  typeof value === 'string' && value.length <= maximum;
const storageId = /^[A-Za-z0-9_-]{1,128}$/u;

const isSubmissionAsset = (
  value: unknown
): value is SubmissionTransactionRecord['assets'][number] => {
  if (!value || typeof value !== 'object') return false;
  const asset = value as Record<string, unknown>;
  return (
    ownKeysAreAllowed(asset, ['policyId', 'assetName', 'quantity']) &&
    text(asset.policyId, 56) &&
    /^[0-9a-f]{56}$/u.test(asset.policyId) &&
    text(asset.assetName, 64) &&
    /^(?:[0-9a-f]{2})*$/u.test(asset.assetName) &&
    text(asset.quantity, 128) &&
    integer.test(asset.quantity)
  );
};

const isSubmissionRecord = (
  value: unknown
): value is SubmissionTransactionRecord => {
  if (!value || typeof value !== 'object') return false;
  const record = value as Record<string, unknown>;
  return (
    ownKeysAreAllowed(record, [
      'transactionId',
      'state',
      'createdAt',
      'amount',
      'fee',
      'transferAmount',
      'isSelfTransfer',
      'amountIsKnown',
      'hasCertificates',
      'type',
      'title',
      'toAddress',
      'assets',
      'dismissed',
      'notified',
    ]) &&
    text(record.transactionId, 64) &&
    /^[0-9a-f]{64}$/u.test(record.transactionId) &&
    typeof record.state === 'string' &&
    submissionStates[record.state] === true &&
    text(record.createdAt, 32) &&
    Number.isFinite(Date.parse(record.createdAt)) &&
    text(record.amount, 128) &&
    decimal.test(record.amount) &&
    text(record.fee, 128) &&
    decimal.test(record.fee) &&
    (record.transferAmount === undefined ||
      (text(record.transferAmount, 128) &&
        decimal.test(record.transferAmount))) &&
    (record.isSelfTransfer === undefined ||
      typeof record.isSelfTransfer === 'boolean') &&
    typeof record.amountIsKnown === 'boolean' &&
    typeof record.hasCertificates === 'boolean' &&
    (record.type === 'expend' || record.type === 'income') &&
    text(record.title, 128) &&
    (record.toAddress === undefined || text(record.toAddress, 256)) &&
    Array.isArray(record.assets) &&
    record.assets.length <= SUBMISSION_ASSET_LIMIT &&
    record.assets.every(isSubmissionAsset) &&
    typeof record.dismissed === 'boolean' &&
    typeof record.notified === 'boolean'
  );
};

export const isSubmissionTransactionsData = (
  value: unknown
): value is SubmissionTransactionsData => {
  if (!value || typeof value !== 'object') return false;
  const root = value as Record<string, unknown>;
  return (
    ownKeysAreAllowed(root, ['version', 'records']) &&
    root.version === 1 &&
    Array.isArray(root.records) &&
    root.records.length <= SUBMISSION_RECORD_LIMIT &&
    root.records.every(isSubmissionRecord)
  );
};

export const parseSubmissionTransactionsData = (
  value: unknown
): SubmissionTransactionsData => {
  if (!value || typeof value !== 'object') return { version: 1, records: [] };
  const root = value as Record<string, unknown>;
  if (root.version !== 1 || !Array.isArray(root.records))
    return { version: 1, records: [] };
  return {
    version: 1,
    records: root.records
      .slice(0, SUBMISSION_RECORD_LIMIT)
      .filter(isSubmissionRecord),
  };
};

/**
 * This api layer provides access to the electron local storage
 * for user settings that are not synced with any coin backend.
 */

export default class LocalStorageApi {
  static get = async (
    key: StorageKey,
    fallbackValue?: any,
    id?: string
  ): Promise<any> => {
    const value = await electronStoreConversation.request({
      type: types.GET,
      key,
      id,
    });
    if (value === undefined) return fallbackValue || '';
    return value;
  };
  static set = async (
    key: StorageKey,
    data: any,
    id?: string
  ): Promise<void> => {
    await electronStoreConversation.request({
      type: types.SET,
      key,
      data: toJS(data),
      id,
    });
  };
  static unset = async (key: StorageKey, id?: string): Promise<void> => {
    await electronStoreConversation.request({
      type: types.DELETE,
      key,
      id,
    });
  };
  static reset = async (): Promise<void> => {
    await electronStoreConversation.request({
      type: types.RESET,
      key: keys.RESET,
    });
  };
  getSubmissionTransactions = async (
    walletId: string
  ): Promise<SubmissionTransactionsData> => {
    if (!storageId.test(walletId))
      throw new Error('Invalid submission storage wallet identity');
    return parseSubmissionTransactionsData(
      await LocalStorageApi.get(keys.SUBMISSION_TRANSACTIONS, null, walletId)
    );
  };
  setSubmissionTransactions = async (
    walletId: string,
    data: SubmissionTransactionsData
  ): Promise<void> => {
    if (!storageId.test(walletId))
      throw new Error('Invalid submission storage wallet identity');
    if (!isSubmissionTransactionsData(data))
      throw new Error('Invalid submission transactions data');
    await LocalStorageApi.set(keys.SUBMISSION_TRANSACTIONS, data, walletId);
  };

  getUserLocale = (): Promise<string> => LocalStorageApi.get(keys.USER_LOCALE);
  setUserLocale = (locale: string): Promise<void> =>
    LocalStorageApi.set(keys.USER_LOCALE, locale);
  unsetUserLocale = (): Promise<void> =>
    LocalStorageApi.unset(keys.USER_LOCALE);
  getUserNumberFormat = (): Promise<string> =>
    LocalStorageApi.get(keys.USER_NUMBER_FORMAT);
  setUserNumberFormat = (numberFormat: string): Promise<void> =>
    LocalStorageApi.set(keys.USER_NUMBER_FORMAT, numberFormat);
  unsetUserNumberFormat = (): Promise<void> =>
    LocalStorageApi.unset(keys.USER_NUMBER_FORMAT);
  getUserDateFormatEnglish = (): Promise<string> =>
    LocalStorageApi.get(keys.USER_DATE_FORMAT_ENGLISH);
  setUserDateFormatEnglish = (dateFormat: string): Promise<void> =>
    LocalStorageApi.set(keys.USER_DATE_FORMAT_ENGLISH, dateFormat);
  unsetUserDateFormatEnglish = (): Promise<void> =>
    LocalStorageApi.unset(keys.USER_DATE_FORMAT_ENGLISH);
  getUserDateFormatJapanese = (): Promise<string> =>
    LocalStorageApi.get(keys.USER_DATE_FORMAT_JAPANESE);
  setUserDateFormatJapanese = (dateFormat: string): Promise<void> =>
    LocalStorageApi.set(keys.USER_DATE_FORMAT_JAPANESE, dateFormat);
  unsetUserDateFormatJapanese = (): Promise<void> =>
    LocalStorageApi.unset(keys.USER_DATE_FORMAT_JAPANESE);
  getUserTimeFormat = (): Promise<string> =>
    LocalStorageApi.get(keys.USER_TIME_FORMAT);
  setUserTimeFormat = (timeFormat: string): Promise<void> =>
    LocalStorageApi.set(keys.USER_TIME_FORMAT, timeFormat);
  unsetUserTimeFormat = (): Promise<void> =>
    LocalStorageApi.unset(keys.USER_TIME_FORMAT);
  getTermsOfUseAcceptance = (): Promise<boolean> =>
    LocalStorageApi.get(keys.TERMS_OF_USE_ACCEPTANCE, false);
  setTermsOfUseAcceptance = (): Promise<void> =>
    LocalStorageApi.set(keys.TERMS_OF_USE_ACCEPTANCE, true);
  unsetTermsOfUseAcceptance = (): Promise<void> =>
    LocalStorageApi.unset(keys.TERMS_OF_USE_ACCEPTANCE);
  getAnalyticsAcceptance = (): Promise<AnalyticsAcceptanceStatus> =>
    LocalStorageApi.get(
      keys.ANALYTICS_ACCEPTANCE,
      AnalyticsAcceptanceStatus.PENDING
    );
  setAnalyticsAcceptance = (status: AnalyticsAcceptanceStatus): Promise<void> =>
    LocalStorageApi.set(keys.ANALYTICS_ACCEPTANCE, status);
  unsetAnalyticsAcceptance = (): Promise<void> =>
    LocalStorageApi.set(
      keys.ANALYTICS_ACCEPTANCE,
      AnalyticsAcceptanceStatus.PENDING
    );
  getUserID = async (): Promise<string> => {
    let userId: string = await LocalStorageApi.get(keys.USER_ID, null);

    if (!userId) {
      userId = uuidv4();
      await LocalStorageApi.set(keys.USER_ID, userId);
    }

    return userId;
  };
  getUserTheme = (): Promise<string> => LocalStorageApi.get(keys.THEME);
  setUserTheme = (theme: string): Promise<void> =>
    LocalStorageApi.set(keys.THEME, theme);
  unsetUserTheme = (): Promise<void> => LocalStorageApi.unset(keys.THEME);
  getDataLayerMigrationAcceptance = (): Promise<boolean> =>
    LocalStorageApi.get(keys.DATA_LAYER_MIGRATION_ACCEPTANCE, false);
  setDataLayerMigrationAcceptance = (): Promise<void> =>
    LocalStorageApi.set(keys.DATA_LAYER_MIGRATION_ACCEPTANCE, true);
  unsetDataLayerMigrationAcceptance = (): Promise<void> =>
    LocalStorageApi.unset(keys.DATA_LAYER_MIGRATION_ACCEPTANCE);
  getCurrencySelected = async (): Promise<string> => {
    const localCurrencySelected: Promise<
      Currency | DeprecatedCurrency | string
    > = await LocalStorageApi.get(
      keys.CURRENCY_SELECTED,
      CURRENCY_DEFAULT_SELECTED
    );
    if (typeof localCurrencySelected === 'string') return localCurrencySelected;

    /**
     *
     * Prior versions were storing the whole Currency object,
     * which could lead different formats (e.g. currency.code or currency.symbol)
     * It now stores only the currency code string,
     * but we need to account for users storing old formats
     *
     * In this case, we also set the correct local code value
     *
     */
    const localCurrencyCode: string =
      get(localCurrencySelected, 'code') ||
      get(localCurrencySelected, 'symbol');
    this.setCurrencySelected(localCurrencyCode);
    return localCurrencyCode;
  };
  setCurrencySelected = (currencyCode: string): Promise<void> =>
    LocalStorageApi.set(keys.CURRENCY_SELECTED, currencyCode);
  unsetCurrencySelected = (): Promise<void> =>
    LocalStorageApi.unset(keys.CURRENCY_SELECTED);
  getCurrencyIsActive = (): Promise<boolean> =>
    LocalStorageApi.get(keys.CURRENCY_ACTIVE, CURRENCY_IS_ACTIVE_BY_DEFAULT);
  setCurrencyIsActive = async (isActive: boolean): Promise<void> =>
    LocalStorageApi.set(keys.CURRENCY_ACTIVE, isActive);
  unsetCurrencyIsActive = (): Promise<void> =>
    LocalStorageApi.unset(keys.CURRENCY_ACTIVE);
  getWalletsLocalData = (): Promise<Record<string, any>> =>
    LocalStorageApi.get(keys.WALLETS, {});
  getWalletLocalData = (walletId: string): Promise<WalletLocalData> =>
    LocalStorageApi.get(
      keys.WALLETS,
      {
        id: walletId,
      },
      walletId
    );
  setWalletLocalData = async (
    walletId: string,
    updatedWalletData?: Record<string, any>
  ): Promise<WalletLocalData> => {
    const currentWalletData = await this.getWalletLocalData(walletId);
    const defaultData = {
      creationDate: new Date(),
    };
    const unmutableData = {
      id: walletId,
    };
    const walletData = Object.assign(
      {},
      defaultData,
      currentWalletData,
      updatedWalletData,
      unmutableData
    );
    await LocalStorageApi.set(keys.WALLETS, toJS(walletData), walletId);
    return walletData;
  };
  unsetWalletLocalData = (walletId: string): Promise<void> =>
    LocalStorageApi.unset(keys.WALLETS, walletId);
  getReadNews = (): Promise<NewsTimestamp[]> =>
    LocalStorageApi.get(keys.READ_NEWS, []);
  markNewsAsRead = async (
    newsTimestamps: NewsTimestamp[]
  ): Promise<NewsTimestamp[]> => {
    const readNews = (await LocalStorageApi.get(keys.READ_NEWS)) || [];

    if (!includes(readNews, newsTimestamps[0])) {
      await LocalStorageApi.set(
        keys.READ_NEWS,
        readNews.concat(newsTimestamps)
      );
    }

    return readNews;
  };
  markNewsAsUnread = async (
    newsTimestamp: NewsTimestamp
  ): Promise<NewsTimestamp[]> => {
    const readNews = (await LocalStorageApi.get(keys.READ_NEWS)) || [];

    if (includes(readNews, newsTimestamp)) {
      await LocalStorageApi.set(
        keys.READ_NEWS,
        without(readNews, newsTimestamp)
      );
    }

    return readNews;
  };
  unsetReadNews = (): Promise<void> => LocalStorageApi.unset(keys.READ_NEWS);
  getWalletMigrationStatus = (): Promise<WalletMigrationStatus> =>
    LocalStorageApi.get(
      keys.WALLET_MIGRATION_STATUS,
      WalletMigrationStatuses.UNSTARTED
    );
  setWalletMigrationStatus = (status: WalletMigrationStatus): Promise<void> =>
    LocalStorageApi.set(keys.WALLET_MIGRATION_STATUS, status);
  unsetWalletMigrationStatus = (): Promise<void> =>
    LocalStorageApi.unset(keys.WALLET_MIGRATION_STATUS);
  getAppAutomaticUpdateFailed = (): Promise<boolean> =>
    LocalStorageApi.get(keys.APP_AUTOMATIC_UPDATE_FAILED, false);
  setAppAutomaticUpdateFailed = (): Promise<void> =>
    LocalStorageApi.set(keys.APP_AUTOMATIC_UPDATE_FAILED, true);
  unsetAppAutomaticUpdateFailed = (): Promise<void> =>
    LocalStorageApi.unset(keys.APP_AUTOMATIC_UPDATE_FAILED);
  getAppUpdateCompleted = (): Promise<string> =>
    LocalStorageApi.get(keys.APP_UPDATE_COMPLETED, false);
  setAppUpdateCompleted = (verstion: string): Promise<void> =>
    LocalStorageApi.set(keys.APP_UPDATE_COMPLETED, verstion, '');
  unsetAppUpdateCompleted = (): Promise<void> =>
    LocalStorageApi.unset(keys.APP_UPDATE_COMPLETED);
  getWalletTokenFavorites = (): Promise<Record<string, boolean>> =>
    LocalStorageApi.get(keys.TOKEN_FAVORITES, {});
  toggleWalletTokenFavorite = async (
    uniqueId: string,
    isFavorite: boolean
  ): Promise<boolean> => {
    const favorites = await this.getWalletTokenFavorites();
    const newFavorites = { ...favorites, [uniqueId]: isFavorite };
    await LocalStorageApi.set(keys.TOKEN_FAVORITES, newFavorites);
    return !isFavorite;
  };
  unsetWalletTokenFavorite = async (uniqueId: string): Promise<void> => {
    const favorites = await this.getWalletTokenFavorites();
    delete favorites[uniqueId];
    await LocalStorageApi.set(keys.TOKEN_FAVORITES, favorites);
  };
  unsetWalletTokenFavorites = async (): Promise<void> =>
    LocalStorageApi.unset(keys.TOKEN_FAVORITES);
  getDRepFavorites = (): Promise<string[]> =>
    LocalStorageApi.get(keys.DREP_FAVORITES, []);
  setDRepFavorites = (favorites: string[]): Promise<void> =>
    LocalStorageApi.set(keys.DREP_FAVORITES, favorites);
  unsetDRepFavorites = (): Promise<void> =>
    LocalStorageApi.unset(keys.DREP_FAVORITES);
  getListViewPreferences = (): Promise<ListViewPreferences> =>
    LocalStorageApi.get(keys.LIST_VIEW_PREFERENCES, {});
  setListViewPreferences = (preferences: ListViewPreferences): Promise<void> =>
    LocalStorageApi.set(keys.LIST_VIEW_PREFERENCES, preferences);
  unsetListViewPreferences = (): Promise<void> =>
    LocalStorageApi.unset(keys.LIST_VIEW_PREFERENCES);
  getAssetsLocalData = (): Promise<AssetLocalData> =>
    LocalStorageApi.get(keys.ASSET_DATA, []);
  unsetAssetsLocalData = (): Promise<void> =>
    LocalStorageApi.unset(keys.ASSET_DATA);
  getAssetLocalData = (
    policyId: string,
    assetName: string
  ): Promise<AssetLocalData> =>
    LocalStorageApi.get(keys.ASSET_DATA, {}, `${policyId}${assetName}`);
  setAssetLocalData = (
    policyId: string,
    assetName: string,
    assetLocalData: AssetLocalData
  ): Promise<void> =>
    LocalStorageApi.set(
      keys.ASSET_DATA,
      assetLocalData,
      `${policyId}${assetName}`
    );
  getSmashServer = (): Promise<string> =>
    LocalStorageApi.get(keys.SMASH_SERVER);
  setSmashServer = (smashServerUrl: string): Promise<void> =>
    LocalStorageApi.set(keys.SMASH_SERVER, smashServerUrl);
  unsetSmashServer = (): Promise<void> =>
    LocalStorageApi.unset(keys.SMASH_SERVER);
  getStakingInfoWasOpen = (): Promise<boolean> =>
    LocalStorageApi.get(keys.STAKING_INFO_WAS_OPEN, false);
  setStakingInfoWasOpen = async (): Promise<void> =>
    LocalStorageApi.set(keys.STAKING_INFO_WAS_OPEN, true);
  unsetStakingInfoWasOpen = (): Promise<void> =>
    LocalStorageApi.unset(keys.STAKING_INFO_WAS_OPEN);
  // Paired Hardware wallets (software <-> hardware wallet / device)
  private readHardwareMetadata = async (key: StorageKey, id?: string) => {
    const data = await LocalStorageApi.get(key, id ? { id } : {}, id);
    const cleanRecord = async (record, recordId: string) => {
      if (!record || typeof record !== 'object') return record;
      if (Object.prototype.hasOwnProperty.call(record, 'disconnected'))
        await LocalStorageApi.unset(key, `${recordId}.disconnected`);
      if (
        Object.prototype.hasOwnProperty.call(
          record.device || {},
          'disconnected'
        )
      )
        await LocalStorageApi.unset(key, `${recordId}.device.disconnected`);
      return hardwareMetadataOnly(record);
    };
    if (id) return cleanRecord(data, id);
    const cleaned = {};
    for (const [recordId, record] of Object.entries(data))
      cleaned[recordId] = await cleanRecord(record, recordId);
    return cleaned;
  };
  getHardwareWalletsLocalData = (): Promise<HardwareWalletsLocalData> =>
    this.readHardwareMetadata(keys.HARDWARE_WALLETS);
  getHardwareWalletLocalData = (
    walletId: string
  ): Promise<HardwareWalletLocalData> =>
    this.readHardwareMetadata(keys.HARDWARE_WALLETS, walletId);
  setHardwareWalletLocalData = async (
    walletId: string,
    data?: Record<string, any>
  ): Promise<HardwareWalletLocalData> => {
    const currentWalletData = await this.getHardwareWalletLocalData(walletId);
    const unmutableData = {
      id: walletId,
    };
    const walletData = hardwareMetadataOnly(
      Object.assign({}, currentWalletData, data, unmutableData)
    );
    await LocalStorageApi.set(
      keys.HARDWARE_WALLETS,
      toJS(walletData),
      walletId
    );
    return walletData;
  };
  unsetHardwareWalletLocalData = (walletId: string): Promise<void> =>
    LocalStorageApi.unset(keys.HARDWARE_WALLETS, walletId);
  unsetHardwareWalletLocalDataAll = async (): Promise<void> =>
    LocalStorageApi.unset(keys.HARDWARE_WALLETS);
  // Recognized Hardware wallet devices
  getHardwareWalletDevices = (): Promise<HardwareWalletsLocalData> =>
    this.readHardwareMetadata(keys.HARDWARE_WALLET_DEVICES);
  getHardwareWalletDevice = (
    deviceId: string
  ): Promise<HardwareWalletLocalData> =>
    this.readHardwareMetadata(keys.HARDWARE_WALLET_DEVICES, deviceId);
  setHardwareWalletDevice = async (
    deviceId: string,
    data?: Record<string, any>
  ): Promise<HardwareWalletLocalData> => {
    const currentDeviceData = await this.getHardwareWalletDevice(deviceId);
    const unmutableData = {
      id: deviceId,
    };
    const deviceData = hardwareMetadataOnly(
      Object.assign({}, currentDeviceData, data, unmutableData)
    );
    await LocalStorageApi.set(
      keys.HARDWARE_WALLET_DEVICES,
      toJS(deviceData),
      deviceId
    );
    return deviceData;
  };
  overrideHardwareWalletDevices = async (
    data: HardwareWalletDevicesType
  ): Promise<void> =>
    LocalStorageApi.set(
      keys.HARDWARE_WALLET_DEVICES,
      toJS(
        Object.fromEntries(
          Object.entries(data).map(([id, device]) => [
            id,
            hardwareMetadataOnly(device),
          ])
        )
      )
    );
  unsetHardwareWalletDevice = (deviceId: string): Promise<void> =>
    LocalStorageApi.unset(keys.HARDWARE_WALLET_DEVICES, deviceId);
  unsetHardwareWalletDevicesAll = async (): Promise<void> =>
    LocalStorageApi.unset(keys.HARDWARE_WALLET_DEVICES);
  setStakePoolsListViewTooltip = async (visited: boolean): Promise<void> =>
    LocalStorageApi.set(keys.STAKE_POOLS_LIST_VIEW_TOOLTIP, visited);
  getStakePoolsListViewTooltip = async (): Promise<boolean> =>
    LocalStorageApi.get(keys.STAKE_POOLS_LIST_VIEW_TOOLTIP, true);
  unsetStakePoolsListViewTooltip = async (): Promise<void> =>
    LocalStorageApi.unset(keys.STAKE_POOLS_LIST_VIEW_TOOLTIP);
  reset = async () => {
    await LocalStorageApi.reset();
  };
}
