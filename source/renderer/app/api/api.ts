import { split, get, map, size, concat, flatten } from 'lodash';
import { action } from 'mobx';
import BigNumber from 'bignumber.js';
import moment from 'moment';
// domains
import Wallet, {
  carriesStakeTarget,
  carriesVoting,
  WalletDelegationStatuses,
  WalletUnits,
} from '../domains/Wallet';
import {
  WalletTransaction,
  TransactionTypes,
  TransactionStates,
  TransactionWithdrawal,
} from '../domains/WalletTransaction';
import WalletAddress from '../domains/WalletAddress';
// Addresses requests
import { getAddresses } from './addresses/requests/getAddresses';
import { getByronWalletAddresses } from './addresses/requests/getByronWalletAddresses';
import { createByronWalletAddress } from './addresses/requests/createByronWalletAddress';
import { constructAddress } from './addresses/requests/constructAddress';
import { inspectAddress } from './addresses/requests/inspectAddress';
// Network requests
import { getNetworkInfo } from './network/requests/getNetworkInfo';
import { getNetworkClock } from './network/requests/getNetworkClock';
import { getNetworkParameters } from './network/requests/getNetworkParameters';
// Transactions requests
import { getTransactionFee } from './transactions/requests/getTransactionFee';
import { getByronWalletTransactionFee } from './transactions/requests/getByronWalletTransactionFee';
import { getTransaction } from './transactions/requests/getTransaction';
import { getTransactionHistory } from './transactions/requests/getTransactionHistory';
import { getLegacyWalletTransactionHistory } from './transactions/requests/getLegacyWalletTransactionHistory';
import { getWithdrawalHistory } from './transactions/requests/getWithdrawalHistory';
import { createTransaction } from './transactions/requests/createTransaction';
import { createByronWalletTransaction } from './transactions/requests/createByronWalletTransaction';
import { deleteLegacyTransaction } from './transactions/requests/deleteLegacyTransaction';
import {
  selectCoins,
  SelectCoinsResponseType,
} from './transactions/requests/selectCoins';
import { createExternalTransaction } from './transactions/requests/createExternalTransaction';
import { getPublicKey } from './transactions/requests/getPublicKey';
import { getICOPublicKey } from './transactions/requests/getICOPublicKey';
import {
  getDappCapabilities,
  getDappTransactionContext,
  signDappTransactions,
  signDappData,
  getDappCip95KeyState,
  submitDappTransaction,
} from './transactions/dappBackend';
import type {
  DappNetwork,
  DappCapabilities,
  DappTransactionContextRequest,
  DappTransactionContext,
  DappWitnessRequest,
  DappWitnessResponse,
  DappDataSignatureRequest,
  DappDataSignatureResponse,
  DappCip95KeyState,
  DappSubmissionRequest,
  DappSubmissionResponse,
} from './transactions/dappBackend';
// Voting requests
import { createWalletSignature } from './voting/requests/createWalletSignature';
import { getCatalystFund } from './voting/requests/getCatalystFund';
// Wallets requests
import { updateSpendingPassword } from './wallets/requests/updateSpendingPassword';
import { updateByronSpendingPassword } from './wallets/requests/updateByronSpendingPassword';
import { deleteWallet } from './wallets/requests/deleteWallet';
import { deleteLegacyWallet } from './wallets/requests/deleteLegacyWallet';
import { exportWalletAsJSON } from './wallets/requests/exportWalletAsJSON';
import { importWalletAsJSON } from './wallets/requests/importWalletAsJSON';
import { getWallets } from './wallets/requests/getWallets';
import { getLegacyWallets } from './wallets/requests/getLegacyWallets';
import { importWalletAsKey } from './wallets/requests/importWalletAsKey';
import { createWallet } from './wallets/requests/createWallet';
import { restoreWallet } from './wallets/requests/restoreWallet';
import { restoreLegacyWallet } from './wallets/requests/restoreLegacyWallet';
import { restoreByronWallet } from './wallets/requests/restoreByronWallet';
import { restoreExportedByronWallet } from './wallets/requests/restoreExportedByronWallet';
import { updateWallet } from './wallets/requests/updateWallet';
import { updateByronWallet } from './wallets/requests/updateByronWallet';
import { getWalletUtxos } from './wallets/requests/getWalletUtxos';
import { getByronWalletUtxos } from './wallets/requests/getByronWalletUtxos';
import { getWallet } from './wallets/requests/getWallet';
import { getWalletPublicKey } from './wallets/requests/getWalletPublicKey';
import { getWalletAccountPublicKey } from './wallets/requests/getWalletAccountPublicKey';
import { getLegacyWallet } from './wallets/requests/getLegacyWallet';
import { transferFundsCalculateFee } from './wallets/requests/transferFundsCalculateFee';
import { transferFunds } from './wallets/requests/transferFunds';
import { createHardwareWallet } from './wallets/requests/createHardwareWallet';
import { getCurrencyList } from './wallets/requests/getCurrencyList';
import { getCurrencyRate } from './wallets/requests/getCurrencyRate';
// Staking
import StakePool from '../domains/StakePool';
// News requests
import { getNews, newsUrl } from './news/requests/getNews';
// Stake Pools request
import { getStakePools } from './staking/requests/getStakePools';
import { quitStakePool } from './staking/requests/quitStakePool';
import { getDelegationFee } from './staking/requests/getDelegationFee';
import { getSmashSettings } from './staking/requests/getSmashSettings';
import { checkSmashServerHealth } from './staking/requests/checkSmashServerHealth';
import { updateSmashSettings } from './staking/requests/updateSmashSettings';
// Governance requests
import { listDReps } from './governance/requests/listDReps';
import { getDRep } from './governance/requests/getDRep';
import { getDRepSummary } from './governance/requests/getDRepSummary';
import type { ApiDRepInfo, ApiDRepSummary } from './governance/types';
// Utility functions
import patchAdaApi from './utils/patchAdaApi';
import { getLegacyWalletId, utcStringToDate } from './utils';
import { logger } from '../utils/logging';
import { hexToString } from '../utils/strings';
import {
  unscrambleMnemonics,
  scrambleMnemonics,
  generateAccountMnemonics,
  generateAdditionalMnemonics,
} from './utils/mnemonics';
import { filterLogData } from '../../../common/utils/logging';
import { normalizeDRepIdentity } from '../utils/governance/normalizeDRepIdentity';
import { derivationPathToAddressPath } from '../utils/hardwareWalletUtils';
// Config constants
import { LOVELACES_PER_ADA } from '../config/numbersConfig';
import {
  SMASH_SERVER_STATUSES,
  SMASH_SERVERS_LIST,
  MIN_REWARDS_REDEMPTION_RECEIVER_BALANCE,
  REWARDS_REDEMPTION_FEE_CALCULATION_AMOUNT,
  DELEGATION_DEPOSIT,
  DELEGATION_ACTIONS,
} from '../config/stakingConfig';
import {
  ADA_CERTIFICATE_MNEMONIC_LENGTH,
  WALLET_RECOVERY_PHRASE_WORD_COUNT,
} from '../config/cryptoConfig';
import { currencyConfig } from '../config/currencyConfig';
// Addresses Types
import type {
  Address,
  GetAddressesRequest,
  CreateByronWalletAddressRequest,
  InspectAddressResponse,
} from './addresses/types';
// Common Types
import type { RequestConfig } from './common/types';
// Network Types
import type {
  GetNetworkInfoResponse,
  NetworkInfoResponse,
  GetNetworkClockResponse,
  NetworkClockResponse,
  GetNetworkParametersResponse,
  GetNetworkParametersApiResponse,
} from './network/types';
// Transactions Types
import {
  Transaction,
  Transactions,
  TransactionFee,
  TransactionWithdrawals,
  GetTransactionFeeRequest,
  GetTransactionFeeResponse,
  CreateTransactionRequest,
  DeleteTransactionRequest,
  GetTransactionRequest,
  GetTransactionsRequest,
  GetTransactionsResponse,
  CoinSelectionsPaymentRequestType,
  CoinSelectionsDelegationRequestType,
  CoinSelectionsResponse,
  CreateExternalTransactionRequest,
  CreateExternalTransactionResponse,
  GetWithdrawalsRequest,
  GetWithdrawalsResponse,
  VotingMetadataType,
  ICOPublicKeyParams,
  ConstructTransactionData,
} from './transactions/types';
// Wallets Types
import {
  AdaWallet,
  AdaWallets,
  WalletNextDelegation,
  DRepDelegation,
  CreateHardwareWalletRequest,
  LegacyAdaWallet,
  LegacyAdaWallets,
  WalletUtxos,
  CreateWalletRequest,
  DeleteWalletRequest,
  RestoreWalletRequest,
  RestoreLegacyWalletRequest,
  RestoreExportedByronWalletRequest,
  UpdateSpendingPasswordRequest,
  ExportWalletToFileRequest,
  GetWalletCertificateRecoveryPhraseRequest,
  GetWalletRecoveryPhraseFromCertificateRequest,
  ImportWalletFromKeyRequest,
  ImportWalletFromFileRequest,
  GetWalletUtxosRequest,
  GetWalletRequest,
  GetWalletPublicKeyRequest,
  TransferFundsCalculateFeeRequest,
  TransferFundsCalculateFeeApiResponse,
  TransferFundsCalculateFeeResponse,
  TransferFundsRequest,
  TransferFundsResponse,
  UpdateWalletRequest,
  GetCurrencyListResponse,
  GetCurrencyRateRequest,
  GetCurrencyRateResponse,
  GetAccountPublicKeyRequest,
} from './wallets/types';
import type { WalletProps } from '../domains/Wallet';
// News Types
import type { GetNewsResponse } from './news/types';
// Staking Types
import type {
  JoinStakePoolRequest,
  GetDelegationFeeRequest,
  DelegationCalculateFeeResponse,
  AdaApiStakePools,
  AdaApiStakePool,
  QuitStakePoolRequest,
  GetRedeemItnRewardsFeeRequest,
  GetRedeemItnRewardsFeeResponse,
  RequestRedeemItnRewardsRequest,
  RequestRedeemItnRewardsResponse,
  GetSmashSettingsApiResponse,
  CheckSmashServerHealthApiResponse,
  PoolMetadataSource,
} from './staking/types';
// Voting Types
import type {
  CreateVotingRegistrationRequest,
  CreateWalletSignatureRequest,
  CatalystFund,
  DelegateVotesParams,
} from './voting/types';
import type { StakePoolProps } from '../domains/StakePool';
import { TlsCertificateNotValidError } from './nodes/errors';
import { getSHA256HexForString } from './utils/hashing';
import { getNewsHash } from './news/requests/getNewsHash';
import { deleteTransaction } from './transactions/requests/deleteTransaction';
import { WALLET_BYRON_KINDS } from '../config/walletRestoreConfig';
import ApiError, { ErrorType } from '../domains/ApiError';
import { formattedAmountToLovelace } from '../utils/formatters';
import type {
  GetAssetsRequest,
  GetAssetsResponse,
  ApiAsset,
  StoredAssetMetadata,
} from './assets/types';
import Asset from '../domains/Asset';
import { getAssets } from './assets/requests/getAssets';
import { getAccountPublicKey } from './wallets/requests/getAccountPublicKey';
import { doesWalletRequireAdaToRemainToSupportTokens } from './utils/apiHelpers';
import { AssetLocalData } from '../types/localDataTypes';
import { handleNotEnoughMoneyError } from './errors';
import { constructTransaction } from './transactions/requests/constructTransaction';
import { signTransaction as signFrozenTransaction } from './transactions/requests/signTransaction';
import { submitTransaction as submitFrozenTransaction } from './transactions/requests/submitTransaction';

const parseCoinSelectionResponse = ({
  delegation,
  coinSelectionResponse: response,
}: {
  delegation?: CoinSelectionsDelegationRequestType;
  coinSelectionResponse: SelectCoinsResponseType;
}) => {
  // @TODO - handle CHANGE parameter on smarter way and change corresponding downstream logic
  const outputs = concat(response.outputs, response.change);
  // Calculate fee from inputs and outputs
  const inputsData = [];
  const outputsData = [];
  const certificatesData = [];
  let totalInputs = new BigNumber(0);
  let totalOutputs = new BigNumber(0);
  map(response.inputs, (input) => {
    const inputAmount = new BigNumber(input.amount.quantity.toString());
    // @ts-ignore ts-migrate(2339) FIXME: Property 'assets' does not exist on type 'unknown'... Remove this comment to see the full error message
    const inputAssets = map(input.assets, (asset) => ({
      policyId: asset.policy_id,
      assetName: asset.asset_name,
      quantity: asset.quantity,
    }));
    totalInputs = totalInputs.plus(inputAmount);
    const inputData = {
      address: input.address,
      amount: input.amount,
      id: input.id,
      index: input.index,
      derivationPath: input.derivation_path,
      assets: inputAssets,
    };
    // @ts-ignore ts-migrate(2339) FIXME: Property 'push' does not exist on type '{}'.
    inputsData.push(inputData);
  });
  map(outputs, (output) => {
    const outputAmount = new BigNumber(output.amount.quantity.toString());
    // @ts-ignore ts-migrate(2339) FIXME: Property 'assets' does not exist on type 'unknown'... Remove this comment to see the full error message
    const outputAssets = map(output.assets, (asset) => ({
      policyId: asset.policy_id,
      assetName: asset.asset_name,
      quantity: asset.quantity,
    }));
    totalOutputs = totalOutputs.plus(outputAmount);
    const outputData = {
      address: output.address,
      amount: output.amount,
      derivationPath: output.derivation_path || null,
      assets: outputAssets,
    };
    // @ts-ignore ts-migrate(2339) FIXME: Property 'push' does not exist on type '{}'.
    outputsData.push(outputData);
  });

  if (response.certificates) {
    map(response.certificates, (certificate) => {
      const certificateData = {
        certificateType: certificate.certificate_type,
        rewardAccountPath: certificate.reward_account_path,
        pool: certificate.pool || null,
        ...(certificate.vote ? { vote: certificate.vote } : {}),
      };
      // @ts-ignore ts-migrate(2339) FIXME: Property 'push' does not exist on type '{}'.
      certificatesData.push(certificateData);
    });
  }

  const withdrawalsData = map(response.withdrawals, (withdrawal) => ({
    stakeAddress: withdrawal.stake_address,
    derivationPath: withdrawal.derivation_path,
    amount: withdrawal.amount,
  }));
  const depositsArray = map(response.deposits_taken, (deposit) =>
    deposit.quantity.toString()
  );
  const deposits = depositsArray.length
    ? BigNumber.sum.apply(null, depositsArray)
    : new BigNumber(0);
  const depositsReturned = map(response.deposits_returned, (deposit) =>
    deposit.quantity.toString()
  );
  let depositsReclaimed: BigNumber;
  if (global.cip30Enabled) {
    depositsReclaimed = depositsReturned.length
      ? BigNumber.sum.apply(null, depositsReturned)
      : new BigNumber(0);
  } else {
    depositsReclaimed =
      delegation?.delegationAction === DELEGATION_ACTIONS.QUIT
        ? new BigNumber(DELEGATION_DEPOSIT).multipliedBy(LOVELACES_PER_ADA)
        : new BigNumber(0);
  }
  const withdrawalsArray = map(response.withdrawals, (withdrawal) =>
    withdrawal.amount.quantity.toString()
  );
  const withdrawals = withdrawalsArray.length
    ? BigNumber.sum.apply(null, withdrawalsArray)
    : new BigNumber(0);

  if (withdrawals) {
    totalOutputs = totalOutputs.minus(withdrawals);
  }

  const fee =
    delegation && delegation.delegationAction === DELEGATION_ACTIONS.QUIT
      ? totalInputs.minus(totalOutputs).plus(depositsReclaimed)
      : totalInputs.minus(totalOutputs).minus(deposits);
  return {
    inputs: inputsData,
    outputs: outputsData,
    certificates: certificatesData,
    withdrawals: withdrawals.gt(0) ? withdrawalsData : [],
    fee: fee.dividedBy(LOVELACES_PER_ADA),
    deposits: deposits.dividedBy(LOVELACES_PER_ADA),
    depositsReclaimed: depositsReclaimed.dividedBy(LOVELACES_PER_ADA),
    metadata: response.metadata || null,
  };
};

export default class AdaApi {
  config: RequestConfig;
  // We need to preserve all asset metadata during single runtime in order
  // to avoid losing it in case of Token Metadata Registry server unavailability
  storedAssetMetadata: StoredAssetMetadata = {};

  constructor(isTest: boolean, config: RequestConfig) {
    this.setRequestConfig(config);
    if (isTest) patchAdaApi(this);
  }

  setRequestConfig(config: RequestConfig) {
    this.config = config;
  }

  getWallets = async (): Promise<Array<Wallet>> => {
    logger.debug('AdaApi::getWallets called');
    const { getHardwareWalletsLocalData } = global.daedalus.api.localStorage;

    try {
      const wallets: Array<AdaWallet | LegacyAdaWallet> = await getWallets(
        this.config
      );
      const legacyWallets: LegacyAdaWallets = await getLegacyWallets(
        this.config
      );
      const hwLocalData = await getHardwareWalletsLocalData();
      logger.debug(
        'AdaApi::getWallets success',
        filterLogData({ wallets, legacyWallets, hwLocalData })
      );
      map(legacyWallets, (legacyAdaWallet) => {
        const extraLegacyWalletProps = {
          address_pool_gap: 0,
          single_address_mode: false,
          // Not needed for legacy wallets
          delegation: {
            active: {
              status: WalletDelegationStatuses.NOT_DELEGATING,
            },
          },
          isLegacy: true,
        };
        wallets.push({ ...legacyAdaWallet, ...extraLegacyWalletProps });
      });
      // @TODO - Remove this once we get hardware wallet flag from WBE
      return await Promise.all(
        wallets.map(async (wallet: AdaWallet) => {
          const { id } = wallet;

          const walletData = hwLocalData[id];

          return _createWalletFromServerData({
            ...wallet,
            isHardwareWallet:
              walletData && walletData.device && size(walletData.device) > 0,
          });
        })
      );
    } catch (error) {
      const isOpaqueShutdownError =
        error != null &&
        typeof error === 'object' &&
        Object.keys(error as Record<string, any>).length === 0;

      const log = isOpaqueShutdownError ? logger.warn : logger.error;

      log('AdaApi::getWallets error', {
        error,
      });
      throw new ApiError(error);
    }
  };
  getWallet = async (request: GetWalletRequest): Promise<Wallet> => {
    logger.debug('AdaApi::getWallet called', {
      parameters: filterLogData(request),
    });

    try {
      const { walletId, isLegacy } = request;
      let wallet;

      if (isLegacy) {
        const legacyWallet: LegacyAdaWallet = await getLegacyWallet(
          this.config,
          {
            walletId,
          }
        );
        const extraLegacyWalletProps = {
          address_pool_gap: 0,
          single_address_mode: false,
          // Not needed for legacy wallets
          delegation: {
            active: {
              status: WalletDelegationStatuses.NOT_DELEGATING,
            },
          },
          isLegacy: true,
        };
        wallet = { ...legacyWallet, ...extraLegacyWalletProps };
      } else {
        wallet = await getWallet(this.config, {
          walletId,
        });
        wallet = await this._withHardwareWalletData(wallet);
      }

      logger.debug('AdaApi::getWallet success', filterLogData({ wallet }));
      return _createWalletFromServerData(wallet);
    } catch (error) {
      logger.error('AdaApi::getWallet error', {
        error,
      });
      throw new ApiError(error);
    }
  };
  getWalletAccountPublicKey = async (walletId: string): Promise<string> => {
    logger.debug('AdaApi::getWalletAccountPublicKey called', {
      parameters: filterLogData({ walletId }),
    });
    try {
      const key = await getWalletAccountPublicKey(this.config, walletId);
      logger.debug('AdaApi::getWalletAccountPublicKey success');
      return key;
    } catch (error) {
      logger.error('AdaApi::getWalletAccountPublicKey error', { error });
      throw new ApiError(error);
    }
  };

  getWalletPublicKey = async (
    request: GetWalletPublicKeyRequest
  ): Promise<string> => {
    logger.debug('AdaApi::getWalletPublicKey called', {
      parameters: filterLogData(request),
    });

    try {
      const { walletId, role, index } = request;
      const walletPublicKey: string = await getWalletPublicKey(this.config, {
        walletId,
        role,
        index,
      });
      logger.debug('AdaApi::getWalletPublicKey success', {
        walletPublicKey,
      });
      return walletPublicKey;
    } catch (error) {
      logger.error('AdaApi::getWalletPublicKey error', {
        error,
      });
      throw new ApiError(error);
    }
  };
  getAccountPublicKey = async (
    request: GetAccountPublicKeyRequest
  ): Promise<string> => {
    logger.debug('AdaApi::getAccountPublicKey called', {
      parameters: filterLogData(request),
    });

    try {
      const { walletId, index, passphrase, extended } = request;
      const accountPublicKey: string = await getAccountPublicKey(this.config, {
        walletId,
        index,
        passphrase,
        extended,
      });
      logger.debug('AdaApi::getAccountPublicKey success');
      return accountPublicKey;
    } catch (error) {
      logger.error('AdaApi::getAccountPublicKey error', {
        error,
      });
      throw new ApiError(error)
        .set('wrongEncryptionPassphrase')
        .where('code', 'bad_request')
        .inc('message', 'passphrase is too short')
        .result();
    }
  };
  getAddresses = async (
    request: GetAddressesRequest
  ): Promise<Array<WalletAddress>> => {
    logger.debug('AdaApi::getAddresses called');
    const { walletId, queryParams, isLegacy } = request;

    try {
      let response = [];

      if (isLegacy) {
        response = await getByronWalletAddresses(
          this.config,
          walletId,
          queryParams
        );
      } else {
        response = await getAddresses(this.config, walletId, queryParams);
        response.reverse();
      }

      logger.debug('AdaApi::getAddresses success');
      return response.map(_createAddressFromServerData);
    } catch (error) {
      logger.error('AdaApi::getAddresses error');
      throw new ApiError(error);
    }
  };
  getTransaction = async (
    request: GetTransactionRequest
  ): Promise<WalletTransaction> => {
    logger.debug('AdaApi::getTransaction called', {
      parameters: request,
    });
    const { walletId, transactionId } = request;

    try {
      const response = await getTransaction(
        this.config,
        walletId,
        transactionId
      );
      logger.debug('AdaApi::getTransaction success', {
        response,
      });
      return _createTransactionFromServerData(response);
    } catch (error) {
      logger.error('AdaApi::getTransaction error', {
        error,
      });
      throw new ApiError(error);
    }
  };
  getDappCollateralHistory = async (walletId: string): Promise<Transactions> =>
    getTransactionHistory(this.config, walletId, { order: 'descending' });

  getTransactions = async (
    request: GetTransactionsRequest
  ): Promise<GetTransactionsResponse> => {
    logger.debug('AdaApi::getTransactions called', {
      parameters: request,
    });
    const { walletId, order, fromDate, toDate, isLegacy } = request;

    const params = Object.assign(
      {},
      {
        order: order || 'descending',
      },
      !!fromDate && {
        start: `${moment.utc(fromDate).format('YYYY-MM-DDTHH:mm:ss')}Z`,
      },
      !!toDate && {
        end: `${moment.utc(toDate).format('YYYY-MM-DDTHH:mm:ss')}Z`,
      }
    );

    try {
      let response;

      if (isLegacy) {
        response = await getLegacyWalletTransactionHistory(
          this.config,
          walletId,
          params
        );
      } else {
        response = await getTransactionHistory(this.config, walletId, params);
      }

      logger.debug('AdaApi::getTransactions success', {
        transactions: response,
      });
      const transactions = response.map((tx) =>
        _createTransactionFromServerData(tx)
      );
      return Promise.resolve({
        transactions,
        total: response.length,
      });
    } catch (error) {
      logger.error('AdaApi::getTransactions error', {
        error,
      });
      throw new ApiError(error);
    } // @API TODO - Filter / Search fine tuning "pending" for V2
    // const requestStats = Object.assign({}, request, {
    //   cachedTransactions: request.cachedTransactions.length,
    // });
    //  logger.debug('AdaApi::searchHistory called', { parameters: requestStats });
    // const requestTimestamp = moment();
    // const params = {
    //   wallet_id: walletId,
    //   page: skip === 0 ? 1 : skip + 1,
    //   per_page: perPage,
    //   sort_by: 'DES[created_at]',
    //   created_at: `LTE[${moment.utc().format('YYYY-MM-DDTHH:mm:ss')}]`,
    //   // ^^ By setting created_at filter to current time we make sure
    //   // all subsequent multi-pages requests load the same set of transactions
    // };
    //
    //
    // const {
    //   walletId,
    //   skip,
    //   limit,
    //   isFirstLoad, // during first load we fetch all wallet's transactions
    //   isRestoreActive, // during restoration we fetch only missing transactions
    //   isRestoreCompleted, // once restoration is done we fetch potentially missing transactions
    //   cachedTransactions,
    // } , unionBy= request;
    //
    //
    // let perPage = limit;
    // const shouldLoadAll = limit === null;
    // if (shouldLoadAll || limit > MAX_TRANSACTIONS_PER_PAGE) {
    //   perPage = MAX_TRANSACTIONS_PER_PAGE;
    // }
    //
    // const params = {
    //   wallet_id: walletId,
    //   page: skip === 0 ? 1 : skip + 1,
    //   per_page: perPage,
    //   sort_by: 'DES[created_at]',
    //   created_at: `LTE[${moment.utc().format('YYYY-MM-DDTHH:mm:ss')}]`,
    //   // ^^ By setting created_at filter to current time we make sure
    //   // all subsequent multi-pages requests load the same set of transactions
    // };
    //
    // const shouldLoadOnlyFresh =
    //   !isFirstLoad && !isRestoreActive && !isRestoreCompleted;
    // if (shouldLoadOnlyFresh) {
    //   const tenMinutesAgo = moment
    //     .utc(Date.now() - TX_AGE_POLLING_THRESHOLD)
    //     .format('YYYY-MM-DDTHH:mm:ss');
    //   // Since we load all transactions in a first load, later on we only care about fresh ones
    //   Object.assign(params, { created_at: `GTE[${tenMinutesAgo}]` });
    // }
    //
    // const pagesToBeLoaded = Math.ceil(limit / params.per_page);
    //
    // try {
    //   // Load first page of transactions
    //   const response: Transactions = await getTransactionHistory(
    //     this.config,
    //     params
    //   );
    //   const { meta, data: txHistory } = response;
    //   const { totalPages, totalEntries: totalTransactions } = meta.pagination;
    //
    //   let transactions = txHistory.map(tx =>
    //     _createTransactionFromServerData(tx)
    //   );
    //
    //   // Load additional pages of transactions
    //   const hasMultiplePages =
    //     totalPages > 1 && (shouldLoadAll || limit > perPage);
    //   if (hasMultiplePages) {
    //     let page = 2;
    //     const hasNextPage = () => {
    //       const hasMorePages = page < totalPages + 1;
    //       if ((isRestoreActive || isRestoreCompleted) && hasMorePages) {
    //         const loadedTransactions = unionBy(
    //           transactions,
    //           cachedTransactions,
    //           'id'
    //         );
    //         const hasMoreTransactions =
    //           totalTransactions - loadedTransactions.length > 0;
    //         return hasMoreTransactions;
    //       }
    //       return hasMorePages;
    //     };
    //     const shouldLoadNextPage = () =>
    //       shouldLoadAll || page <= pagesToBeLoaded;
    //
    //     if (isRestoreActive || isRestoreCompleted) {
    //       const latestLoadedTransactionDate = transactions[0].date;
    //       const latestLoadedTransactionDateString = moment
    //         .utc(latestLoadedTransactionDate)
    //         .format('YYYY-MM-DDTHH:mm:ss');
    //       // During restoration we need to fetch only transactions older than the latest loaded one
    //       // as this ensures that both totalPages and totalEntries remain unchanged throughout
    //       // subsequent page loads (as in the meantime new transactions can be discovered)
    //       Object.assign(params, {
    //         created_at: `LTE[${latestLoadedTransactionDateString}]`,
    //       });
    //     }
    //
    //     for (page; hasNextPage() && shouldLoadNextPage(); page++) {
    //       const { data: pageHistory } = await getTransactionHistory(
    //         this.config,
    //         Object.assign(params, { page })
    //       );
    //       transactions.push(
    //         ...pageHistory.map(tx => _createTransactionFromServerData(tx))
    //       );
    //     }
    //   }
    //
    //   // Merge newly loaded and previously loaded transactions
    //   // - unionBy also serves the purpose of removing transaction duplicates
    //   //   which may occur as a side-effect of transaction request pagination
    //   //   as multi-page requests are not executed at the exact same time!
    //   transactions = unionBy(transactions, cachedTransactions, 'id');
    //
    //   // Enforce the limit in case we are not loading all transactions
    //   if (!shouldLoadAll) transactions.splice(limit);
    //
    //   const total = transactions.length;
    //
    //   const responseStats = {
    //     apiRequested: limit || 'all',
    //     apiFiltered: shouldLoadOnlyFresh ? 'fresh' : '',
    //     apiReturned: totalTransactions,
    //     apiPagesTotal: totalPages,
    //     apiPagesRequested: params.page,
    //     daedalusCached: cachedTransactions.length,
    //     daedalusLoaded: total - cachedTransactions.length,
    //     daedalusTotal: total,
    //     requestDurationInMs: moment
    //       .duration(moment().diff(requestTimestamp))
    //       .as('milliseconds'),
    //   };
    //   logger.debug(
    //     `AdaApi::searchHistory success: ${total} transactions loaded`,
    //     { responseStats }
    //   );
    //   return new Promise(resolve => resolve({ transactions, total }));
    // } catch (error) {
    //   logger.error('AdaApi::searchHistory error', { error });
    //   throw new GenericApiError(error);
    // }
  };
  getAssets = async (request: GetAssetsRequest): Promise<GetAssetsResponse> => {
    logger.debug('AdaApi::getAssets called', {
      parameters: request,
    });
    const { walletId } = request;

    try {
      const response = await getAssets(this.config, {
        walletId,
      });
      logger.debug('AdaApi::getAssets success', {
        assets: response,
      });
      const assetsLocalData =
        await global.daedalus.api.localStorage.getAssetsLocalData();
      logger.debug('AdaApi::getAssetsLocalData success', {
        assetsLocalData,
      });
      const assets = response.map((asset) =>
        _createAssetFromServerData(
          asset,
          assetsLocalData[asset.policy_id + asset.asset_name] || {},
          this.storedAssetMetadata
        )
      );
      return new Promise((resolve) =>
        resolve({
          assets,
          total: response.length,
        })
      );
    } catch (error) {
      logger.error('AdaApi::getAssets error', {
        error,
      });
      throw new ApiError(error);
    }
  };
  getWithdrawals = async (
    request: GetWithdrawalsRequest
  ): Promise<GetWithdrawalsResponse> => {
    logger.debug('AdaApi::getWithdrawals called', {
      parameters: request,
    });
    const { walletId } = request;

    try {
      const response = await getWithdrawalHistory(this.config, walletId);
      logger.debug('AdaApi::getWithdrawals success', {
        transactions: response,
      });
      let withdrawals = new BigNumber(0);
      const outgoingTransactions = response.filter(
        (tx: Transaction) =>
          tx.direction === 'outgoing' && tx.status === 'in_ledger'
      );
      outgoingTransactions.forEach((tx: Transaction) => {
        tx.withdrawals.forEach((w: TransactionWithdrawals) => {
          const withdrawal = new BigNumber(
            w.amount.quantity.toString()
          ).dividedBy(LOVELACES_PER_ADA);
          withdrawals = withdrawals.plus(withdrawal);
        });
      });
      return {
        withdrawals,
      };
    } catch (error) {
      logger.error('AdaApi::getWithdrawals error', {
        error,
      });
      throw new ApiError(error);
    }
  };
  createWallet = async (request: CreateWalletRequest): Promise<Wallet> => {
    logger.debug('AdaApi::createWallet called', {
      parameters: filterLogData(request),
    });
    const { name, mnemonic, spendingPassword } = request;

    try {
      const walletInitData = {
        name,
        // @ts-ignore ts-migrate(2345) FIXME: Argument of type 'string[]' is not assignable to p... Remove this comment to see the full error message
        mnemonic_sentence: split(mnemonic, ' '),
        passphrase: spendingPassword,
      };
      const wallet: AdaWallet = await createWallet(this.config, {
        walletInitData,
      });
      logger.debug('AdaApi::createWallet success', filterLogData({ wallet }));
      return _createWalletFromServerData(wallet);
    } catch (error) {
      logger.error('AdaApi::createWallet error', {
        error,
      });
      throw new ApiError(error);
    }
  };
  createLegacyWallet = async (
    request: CreateWalletRequest
  ): Promise<Wallet> => {
    logger.debug('AdaApi::createLegacyWallet called', {
      parameters: filterLogData(request),
    });
    const { name, mnemonic, spendingPassword } = request;

    try {
      const walletInitData = {
        name,
        // @ts-ignore ts-migrate(2345) FIXME: Argument of type 'string[]' is not assignable to p... Remove this comment to see the full error message
        mnemonic_sentence: split(mnemonic, ' '),
        passphrase: spendingPassword,
      };
      const legacyWallet: LegacyAdaWallet = await restoreByronWallet(
        this.config,
        {
          walletInitData,
        },
        'random'
      );
      // Generate address for the newly created Byron wallet
      const { id: walletId } = legacyWallet;
      const address: Address = await createByronWalletAddress(this.config, {
        passphrase: spendingPassword,
        walletId,
      });
      logger.debug('AdaApi::createByronWalletAddress success', {
        address,
      });
      const extraLegacyWalletProps = {
        address_pool_gap: 0,
        single_address_mode: false,
        // Not needed for legacy wallets
        delegation: {
          active: {
            status: WalletDelegationStatuses.NOT_DELEGATING,
          },
        },
        isLegacy: true,
        assets: {
          available: [],
          total: [],
        },
      };
      const wallet: AdaWallet = { ...legacyWallet, ...extraLegacyWalletProps };
      logger.debug('AdaApi::createLegacyWallet success', {
        wallet,
      });
      return _createWalletFromServerData(wallet);
    } catch (error) {
      logger.error('AdaApi::createLegacyWallet error', {
        error,
      });
      throw new ApiError(error);
    }
  };
  deleteWallet = async (request: DeleteWalletRequest): Promise<boolean> => {
    logger.debug('AdaApi::deleteWallet called', {
      parameters: filterLogData(request),
    });

    try {
      const { walletId, isLegacy } = request;
      let response;

      if (isLegacy) {
        response = await deleteLegacyWallet(this.config, {
          walletId,
        });
      } else {
        response = await deleteWallet(this.config, {
          walletId,
        });
      }

      logger.debug('AdaApi::deleteWallet success', {
        response,
      });
      return true;
    } catch (error) {
      logger.error('AdaApi::deleteWallet error', {
        error,
      });
      throw new ApiError(error);
    }
  };
  /**
   * Builds, signs and submits a transaction of a Shelley wallet. The node's
   * answer to the submission is returned to the caller before the wallet
   * records anything, so a refused transaction leaves no pending entry.
   */
  submitSoftwareTransaction = async ({
    walletId,
    data,
    passphrase,
  }: {
    walletId: string;
    data: ConstructTransactionData['data'];
    passphrase: string;
  }): Promise<{ id: string }> => {
    const { transaction } = await constructTransaction(this.config, {
      walletId,
      data,
    });
    const signed = await signFrozenTransaction(this.config, {
      walletId,
      transaction,
      passphrase,
    });
    return submitFrozenTransaction(this.config, {
      walletId,
      transaction: signed.transaction,
    });
  };
  createTransaction = async (
    request: CreateTransactionRequest & {
      hasAssetsRemainingAfterTransaction: boolean;
    }
  ): Promise<WalletTransaction | { id: string }> => {
    logger.debug('AdaApi::createTransaction called', {
      parameters: filterLogData(request),
    });
    const {
      walletId,
      address,
      amount,
      passphrase,
      isLegacy,
      assets,
      withdrawal = TransactionWithdrawal,
      hasAssetsRemainingAfterTransaction,
    } = request;

    try {
      const data = {
        payments: [
          {
            address,
            amount: {
              quantity: amount,
              unit: WalletUnits.LOVELACE as const,
            },
            assets,
          },
        ],
        passphrase,
      };
      let response: Transaction;

      if (!isLegacy && !global.cip30Enabled) {
        const submitted = await this.submitSoftwareTransaction({
          walletId,
          passphrase,
          data: {
            encoding: 'base16',
            payments: [
              {
                address,
                amount: data.payments[0].amount,
                ...(assets?.length ? { assets } : {}),
              },
            ],
            withdrawal: TransactionWithdrawal,
          },
        });
        logger.debug('AdaApi::createTransaction success', {
          transaction: submitted,
        });
        return submitted;
      }

      if (isLegacy) {
        response = await createByronWalletTransaction(this.config, {
          walletId,
          data,
        });
      } else {
        response = await createTransaction(this.config, {
          walletId,
          // @ts-ignore ts-migrate(2322) FIXME: Type '{ withdrawal: TransactionWithdrawalType; pay... Remove this comment to see the full error message
          data: { ...data, withdrawal },
        });
      }

      logger.debug('AdaApi::createTransaction success', {
        transaction: response,
      });
      return _createTransactionFromServerData(response);
    } catch (error) {
      logger.error('AdaApi::createTransaction error', {
        error:
          error instanceof Error
            ? {
                message: error.message,
                stack: error.stack,
                // @ts-ignore
                statusCode: error.statusCode,
                // @ts-ignore
                responseBody: error.responseBody,
                // @ts-ignore
                code: error.code,
              }
            : error,
      });

      const rawError =
        error instanceof Error
          ? {
              code:
                typeof (error as any).statusCode === 'number' &&
                (error as any).statusCode >= 500
                  ? ('wallet_internal_error' as const)
                  : ('network_unreachable' as const),
              message: error.message,
            }
          : error;

      const apiError = new ApiError(rawError)
        .set('wrongEncryptionPassphrase')
        .where('code', 'bad_request')
        .inc('message', 'passphrase is too short')
        .set('conwayWalletNotDelegatedToDRep')
        .where('code', 'created_invalid_transaction')
        .inc('message', 'ConwayWdrlNotDelegatedToDRep')
        .set('conwayWalletNotDelegatedToDRep')
        .where('code', 'withdrawal_not_possible_without_vote')
        .set('transactionIsTooBig', true)
        .where('code', 'transaction_is_too_big');

      const { requiresAdaToRemainToSupportNativeTokens, adaToProceed } =
        doesWalletRequireAdaToRemainToSupportTokens(
          error,
          hasAssetsRemainingAfterTransaction
        );
      if (requiresAdaToRemainToSupportNativeTokens) {
        apiError.set('cannotLeaveWalletEmpty', true, {
          adaAmount: adaToProceed,
        });
      }

      throw apiError.result();
    }
  };
  // For testing purpose ONLY
  createExpiredTransaction = async (request: any): Promise<any> => {
    if (global.environment.isDev) {
      logger.debug('AdaApi::createTransaction called', {
        parameters: filterLogData(request),
      });
      const {
        walletId,
        address,
        amount,
        passphrase,
        isLegacy,
        withdrawal = TransactionWithdrawal,
        ttl,
      } = request;

      try {
        const data = {
          payments: [
            {
              address,
              amount: {
                quantity: amount,
                unit: WalletUnits.LOVELACE as const,
              },
            },
          ],
          passphrase,
          time_to_live: {
            quantity: ttl,
            unit: 'second',
          },
        };
        let response: Transaction;

        if (isLegacy) {
          response = await createByronWalletTransaction(this.config, {
            walletId,
            data,
          });
        } else {
          response = await createTransaction(this.config, {
            walletId,
            // @ts-ignore ts-migrate(2322) FIXME: Type '{ withdrawal: any; payments: { address: any;... Remove this comment to see the full error message
            data: { ...data, withdrawal },
          });
        }

        logger.debug('AdaApi::createTransaction success', {
          transaction: response,
        });
        return _createTransactionFromServerData(response);
      } catch (error) {
        logger.error('AdaApi::createTransaction error', {
          error:
            error instanceof Error
              ? {
                  message: error.message,
                  stack: error.stack,
                  // @ts-ignore
                  statusCode: error.statusCode,
                  // @ts-ignore
                  responseBody: error.responseBody,
                  // @ts-ignore
                  code: error.code,
                }
              : error,
        });
        const rawError =
          error instanceof Error
            ? {
                code:
                  typeof (error as any).statusCode === 'number' &&
                  (error as any).statusCode >= 500
                    ? ('wallet_internal_error' as const)
                    : ('network_unreachable' as const),
                message: error.message,
              }
            : error;
        throw new ApiError(rawError)
          .set('wrongEncryptionPassphrase')
          .where('code', 'bad_request')
          .inc('message', 'passphrase is too short')
          .set('transactionIsTooBig', true)
          .where('code', 'transaction_is_too_big')
          .result();
      }
    }

    return null;
  };
  calculateTransactionFee = async (
    request: GetTransactionFeeRequest
  ): Promise<GetTransactionFeeResponse> => {
    logger.debug('AdaApi::calculateTransactionFee called', {
      parameters: filterLogData(request),
    });
    const {
      walletId,
      address,
      amount,
      assets,
      walletBalance,
      availableBalance,
      rewardsBalance,
      isLegacy,
      withdrawal = TransactionWithdrawal,
    } = request;

    try {
      const data = {
        payments: [
          {
            address,
            amount: {
              quantity: amount,
              unit: WalletUnits.LOVELACE as const,
            },
            assets,
          },
        ],
      };
      let response: TransactionFee;

      if (isLegacy) {
        response = await getByronWalletTransactionFee(this.config, {
          walletId,
          data,
        });
      } else {
        response = await getTransactionFee(this.config, {
          walletId,
          // @ts-ignore ts-migrate(2322) FIXME: Type '{ withdrawal: TransactionWithdrawalType; pay... Remove this comment to see the full error message
          data: { ...data, withdrawal },
        });
      }

      const formattedTxAmount = new BigNumber(amount.toString()).dividedBy(
        LOVELACES_PER_ADA
      );

      const { fee, minimumAda } = _createTransactionFeeFromServerData(response);

      const amountWithFee = formattedTxAmount.plus(fee);
      // @ts-ignore ts-migrate(2304) FIXME: Cannot find name 'Array'.
      const isRewardsRedemptionRequest = Array.isArray(withdrawal);

      if (!isRewardsRedemptionRequest && amountWithFee.gt(walletBalance)) {
        // Amount + fees exceeds walletBalance:
        // = show "Not enough Ada for fees. Try sending a smaller amount."
        throw new ApiError().result('cannotCoverFee');
      }

      logger.debug('AdaApi::calculateTransactionFee success', {
        transactionFee: response,
      });
      return {
        fee,
        minimumAda,
      };
    } catch (error) {
      handleNotEnoughMoneyError(error, {
        walletBalance,
        availableBalance,
        rewardsBalance,
      });
    }
  };

  selectCoins = async (request: {
    walletId: string;
    walletBalance: BigNumber;
    availableBalance: BigNumber;
    rewardsBalance: BigNumber;
    payments?: CoinSelectionsPaymentRequestType;
    delegation?: CoinSelectionsDelegationRequestType;
    metadata?: VotingMetadataType;
  }): Promise<CoinSelectionsResponse> => {
    logger.debug('AdaApi::selectCoins called', {
      parameters: filterLogData(request),
    });
    const {
      walletId,
      payments,
      delegation,
      walletBalance,
      availableBalance,
      rewardsBalance,
      metadata,
    } = request;

    try {
      let data;

      if (delegation) {
        data = {
          delegation_action: {
            action: delegation.delegationAction,
            pool: delegation.poolId,
          },
        };
      } else if (payments) {
        data = {
          payments: [
            {
              address: payments.address,
              amount: {
                quantity: payments.amount,
                unit: WalletUnits.LOVELACE as const,
              },
              assets: payments.assets,
            },
          ],
          withdrawal: TransactionWithdrawal,
          metadata: metadata || null,
        };
      } else {
        throw new Error('Missing parameters!');
      }

      const coinSelectionResponse = await selectCoins(this.config, {
        walletId,
        data,
      });

      const extendedResponse = parseCoinSelectionResponse({
        delegation,
        coinSelectionResponse,
      });

      logger.debug('AdaApi::selectCoins success', {
        extendedResponse,
      });
      return extendedResponse;
    } catch (error) {
      logger.error('AdaApi::selectCoins error', {
        error,
      });

      handleNotEnoughMoneyError(error, {
        walletBalance,
        availableBalance,
        rewardsBalance,
      });
    }
  };

  constructTransaction = async (params: ConstructTransactionData) => {
    logger.debug('AdaApi::constructTransaction called', {
      parameters: filterLogData(params),
    });

    try {
      const {
        transaction,
        coin_selection,
        fee: { quantity },
      } = await constructTransaction(this.config, params);

      const result = {
        transaction,
        coinSelection: parseCoinSelectionResponse({
          coinSelectionResponse: coin_selection,
        }),
        fee: new BigNumber(quantity.toString()).dividedBy(LOVELACES_PER_ADA),
      };

      logger.debug('AdaApi::constructTransaction success', {
        result,
      });

      return result;
    } catch (error) {
      logger.debug('AdaApi::constructTransaction error', {
        error,
      });

      throw new ApiError(error).result();
    }
  };
  signTransaction = async (params: {
    walletId: string;
    transaction: string;
    passphrase: string;
  }): Promise<{ transaction: string }> => {
    try {
      return await signFrozenTransaction(this.config, params);
    } catch (error) {
      throw new ApiError(error).result();
    }
  };

  submitTransaction = async (params: {
    walletId: string;
    transaction: string;
  }): Promise<{ id: string }> => {
    try {
      return await submitFrozenTransaction(this.config, params);
    } catch (error) {
      throw new ApiError(error).result();
    }
  };

  submitHardwareTransaction = async ({
    walletId,
    signedTransaction,
  }: {
    walletId: string;
    signedTransaction: string;
  }): Promise<CreateExternalTransactionResponse> => {
    try {
      return await submitFrozenTransaction(this.config, {
        walletId,
        transaction: signedTransaction,
      });
    } catch (error) {
      logger.error('AdaApi::submitHardwareTransaction error', {
        error,
      });

      const apiError = new ApiError(error)
        .set('conwayWalletNotDelegatedToDRep')
        .where('code', 'created_invalid_transaction')
        .inc('message', 'ConwayWdrlNotDelegatedToDRep');

      throw apiError.result();
    }
  };

  createExternalTransaction = async (
    request: CreateExternalTransactionRequest
  ): Promise<CreateExternalTransactionResponse> => {
    const { signedTransactionBlob } = request;

    try {
      const response = await createExternalTransaction(this.config, {
        signedTransactionBlob,
      });
      return response;
    } catch (error) {
      logger.error('AdaApi::createExternalTransaction error', {
        error,
      });

      const apiError = new ApiError(error)
        .set('conwayWalletNotDelegatedToDRep')
        .where('code', 'created_invalid_transaction')
        .inc('message', 'ConwayWdrlNotDelegatedToDRep');

      throw apiError.result();
    }
  };

  getDappCapabilities = (expected: {
    sourceRevision: string;
    network: DappNetwork;
  }): Promise<DappCapabilities> => getDappCapabilities(this.config, expected);

  getDappTransactionContext = ({
    walletId,
    request,
  }: {
    walletId: string;
    request: DappTransactionContextRequest;
  }): Promise<DappTransactionContext> =>
    getDappTransactionContext(this.config, walletId, request);

  signDappTransactions = ({
    walletId,
    request,
  }: {
    walletId: string;
    request: DappWitnessRequest;
  }): Promise<DappWitnessResponse> =>
    signDappTransactions(this.config, walletId, request);

  signDappData = ({
    walletId,
    request,
  }: {
    walletId: string;
    request: DappDataSignatureRequest;
  }): Promise<DappDataSignatureResponse> =>
    signDappData(this.config, walletId, request);

  getDappCip95KeyState = (walletId: string): Promise<DappCip95KeyState> =>
    getDappCip95KeyState(this.config, walletId);

  submitDappTransaction = ({
    walletId,
    request,
  }: {
    walletId: string;
    request: DappSubmissionRequest;
  }): Promise<DappSubmissionResponse> =>
    submitDappTransaction(this.config, walletId, request);
  inspectAddress = async (request: {
    addressId: string;
  }): Promise<InspectAddressResponse> => {
    logger.debug('AdaApi::inspectAddress called', {
      parameters: filterLogData(request),
    });
    const { addressId } = request;

    try {
      const response = await inspectAddress(this.config, {
        addressId,
      });
      logger.debug('AdaApi::inspectAddress success', {
        response,
      });
      return response;
    } catch (error) {
      logger.error('AdaApi::inspectAddress error', {
        error,
      });
      throw new ApiError(error);
    }
  };
  getPublicKey = async (request: any): Promise<any> => {
    logger.debug('AdaApi::getPublicKey called', {
      parameters: filterLogData(request),
    });
    const { walletId, role, index } = request;

    try {
      const response = await getPublicKey(this.config, {
        walletId,
        role,
        index,
      });
      logger.debug('AdaApi::getPublicKey success', {
        response,
      });
      return response;
    } catch (error) {
      logger.error('AdaApi::getPublicKey error', {
        error,
      });
      throw new ApiError(error);
    }
  };
  getICOPublicKey = async (request: ICOPublicKeyParams): Promise<string> => {
    logger.debug('AdaApi::getICOPublicKey called', {
      parameters: filterLogData(request),
    });

    try {
      const response = await getICOPublicKey(this.config, request);
      logger.debug('AdaApi::getICOPublicKey success', {
        icoPublicKey: response,
      });
      // @ts-ignore ts-migrate(2322) FIXME: Type 'Transaction' is not assignable to type 'stri... Remove this comment to see the full error message
      return response;
    } catch (error) {
      logger.error('AdaApi::getICOPublicKey error', {
        error,
      });
      throw new ApiError(error)
        .set('wrongEncryptionPassphrase')
        .where('code', 'bad_request')
        .inc('message', 'passphrase is too short')
        .result();
    }
  };
  constructAddress = async (request: any): Promise<any> => {
    const { data } = request;

    try {
      const response = await constructAddress(this.config, {
        data,
      });
      logger.debug('AdaApi::constructAddress success', {
        response,
      });
      return response;
    } catch (error) {
      logger.error('AdaApi::constructAddress error', {
        error,
      });
      throw new ApiError(error);
    }
  };
  createAddress = async (
    request: CreateByronWalletAddressRequest
  ): Promise<WalletAddress> => {
    logger.debug('AdaApi::createAddress called', {
      parameters: filterLogData(request),
    });
    const { addressIndex, walletId, passphrase: passwordString } = request;
    const passphrase = passwordString || '';

    try {
      const address: Address = await createByronWalletAddress(this.config, {
        passphrase,
        walletId,
        addressIndex,
      });
      logger.debug('AdaApi::createAddress success', {
        address,
      });
      return _createAddressFromServerData(address);
    } catch (error) {
      logger.error('AdaApi::createAddress error', {
        error,
      });
      throw new ApiError(error)
        .set('wrongEncryptionPassphrase')
        .where('code', 'bad_request')
        .inc('message', 'passphrase is too short')
        .result();
    }
  };
  deleteTransaction = async (
    request: DeleteTransactionRequest
  ): Promise<void> => {
    logger.debug('AdaApi::deleteTransaction called', {
      parameters: request,
    });
    const { walletId, transactionId, isLegacy } = request;

    try {
      let response;

      if (isLegacy) {
        response = await deleteLegacyTransaction(this.config, {
          walletId,
          transactionId,
        });
      } else {
        response = await deleteTransaction(this.config, {
          walletId,
          transactionId,
        });
      }

      logger.debug('AdaApi::deleteTransaction success', response);
    } catch (error) {
      logger.error('AdaApi::deleteTransaction error', {
        error,
      }); // In this particular call we don't need to handle the error in the UI
      // The only reason transaction canceling would fail is if the transaction
      // is no longer pending - in which case there is nothing we can do.
    }
  };
  isValidCertificateMnemonic = (mnemonic: string): boolean =>
    mnemonic.split(' ').length === ADA_CERTIFICATE_MNEMONIC_LENGTH;

  getWalletRecoveryPhrase(): Promise<Array<string>> {
    logger.debug('AdaApi::getWalletRecoveryPhrase called');

    try {
      const response: Promise<Array<string>> = new Promise((resolve) =>
        resolve(generateAccountMnemonics(WALLET_RECOVERY_PHRASE_WORD_COUNT))
      );
      logger.debug('AdaApi::getWalletRecoveryPhrase success');
      return response;
    } catch (error) {
      logger.error('AdaApi::getWalletRecoveryPhrase error', {
        error,
      });
      throw new ApiError(error);
    }
  }

  getWalletCertificateAdditionalMnemonics(): Promise<Array<string>> {
    logger.debug('AdaApi::getWalletCertificateAdditionalMnemonics called');

    try {
      const response: Promise<Array<string>> = new Promise((resolve) =>
        resolve(generateAdditionalMnemonics())
      );
      logger.debug('AdaApi::getWalletCertificateAdditionalMnemonics success');
      return response;
    } catch (error) {
      logger.error('AdaApi::getWalletCertificateAdditionalMnemonics error', {
        error,
      });
      throw new ApiError(error);
    }
  }

  getWalletCertificateRecoveryPhrase(
    request: GetWalletCertificateRecoveryPhraseRequest
  ): Promise<Array<string>> {
    logger.debug('AdaApi::getWalletCertificateRecoveryPhrase called');
    const { passphrase, input: scrambledInput } = request;

    try {
      const response: Promise<Array<string>> = new Promise((resolve) =>
        resolve(
          scrambleMnemonics({
            passphrase,
            scrambledInput,
          })
        )
      );
      logger.debug('AdaApi::getWalletCertificateRecoveryPhrase success');
      return response;
    } catch (error) {
      logger.error('AdaApi::getWalletCertificateRecoveryPhrase error', {
        error,
      });
      throw new ApiError(error);
    }
  }

  getWalletRecoveryPhraseFromCertificate(
    request: GetWalletRecoveryPhraseFromCertificateRequest
  ): Promise<Array<string>> {
    logger.debug('AdaApi::getWalletRecoveryPhraseFromCertificate called');
    const { passphrase, scrambledInput } = request;

    try {
      const response = unscrambleMnemonics({
        passphrase,
        scrambledInput,
      });
      logger.debug('AdaApi::getWalletRecoveryPhraseFromCertificate success');
      return Promise.resolve(response);
    } catch (error) {
      logger.error('AdaApi::getWalletRecoveryPhraseFromCertificate error', {
        error,
      });
      const errorRejection = new ApiError(error)
        .set('invalidMnemonic', true)
        .result();
      return Promise.reject(errorRejection);
    }
  }

  restoreWallet = async (request: RestoreWalletRequest): Promise<Wallet> => {
    logger.debug('AdaApi::restoreWallet called', {
      parameters: filterLogData(request),
    });
    const { recoveryPhrase, walletName, spendingPassword } = request;
    const walletInitData = {
      name: walletName,
      mnemonic_sentence: recoveryPhrase,
      passphrase: spendingPassword,
    };

    try {
      const wallet: AdaWallet = await restoreWallet(this.config, {
        walletInitData,
      });
      logger.debug('AdaApi::restoreWallet success', filterLogData({ wallet }));
      return _createWalletFromServerData(wallet);
    } catch (error) {
      logger.error('AdaApi::restoreWallet error', {
        error,
      });
      throw new ApiError(error)
        .set('forbiddenMnemonic')
        .where('message', 'JSONValidationFailed')
        .inc(
          'diagnostic.validationError',
          'Forbidden Mnemonic: an example Mnemonic has been submitted'
        )
        .set('forbiddenMnemonic')
        .where('code', 'invalid_restoration_parameters')
        .result();
    }
  };
  createHardwareWallet = async (
    request: CreateHardwareWalletRequest
  ): Promise<Wallet> => {
    logger.debug('AdaApi::createHardwareWallet called', {
      parameters: filterLogData(request),
    });
    const { walletName, accountPublicKey } = request;
    const walletInitData = {
      name: walletName,
      account_public_key: accountPublicKey,
    };

    try {
      const hardwareWallet: AdaWallet = await createHardwareWallet(
        this.config,
        {
          walletInitData,
        }
      );
      const wallet = { ...hardwareWallet, isHardwareWallet: true };
      logger.debug(
        'AdaApi::createHardwareWallet success',
        filterLogData({ wallet })
      );
      return _createWalletFromServerData(wallet);
    } catch (error) {
      logger.error('AdaApi::createHardwareWallet error', {
        error,
      });
      throw new ApiError(error);
    }
  };
  getCurrencyList = async (): Promise<GetCurrencyListResponse> => {
    try {
      const apiResponse = await getCurrencyList();
      const response: GetCurrencyListResponse =
        currencyConfig.responses.list(apiResponse);
      logger.debug('AdaApi::getCurrencyList success', {
        response,
      });
      return response;
    } catch (error) {
      logger.error('AdaApi::getCurrencyList error', {
        error,
      });
      throw new ApiError(error);
    }
  };
  getCurrencyRate = async (
    currency: GetCurrencyRateRequest
  ): Promise<GetCurrencyRateResponse> => {
    try {
      const apiResponse = await getCurrencyRate(currency);
      const response: GetCurrencyRateResponse =
        currencyConfig.responses.rate(apiResponse);
      logger.debug('AdaApi::getCurrencyRate success', {
        response,
      });
      return response;
    } catch (error) {
      logger.error('AdaApi::getCurrencyRate error', {
        error,
      });
      throw new ApiError(error);
    }
  };
  restoreLegacyWallet = async (
    request: RestoreLegacyWalletRequest
  ): Promise<Wallet> => {
    logger.debug('AdaApi::restoreLegacyWallet called', {
      parameters: filterLogData(request),
    });
    const { recoveryPhrase, walletName, spendingPassword } = request;
    const walletInitData = {
      style: 'random',
      name: walletName,
      mnemonic_sentence: recoveryPhrase,
      passphrase: spendingPassword,
    };

    try {
      const legacyWallet: LegacyAdaWallet = await restoreLegacyWallet(
        this.config,
        {
          walletInitData,
        }
      );
      const extraLegacyWalletProps = {
        address_pool_gap: 0,
        single_address_mode: false,
        // Not needed for legacy wallets
        delegation: {
          active: {
            status: WalletDelegationStatuses.NOT_DELEGATING,
          },
        },
        isLegacy: true,
      };
      const wallet = { ...legacyWallet, ...extraLegacyWalletProps };
      logger.debug('AdaApi::restoreLegacyWallet success', {
        wallet,
      });
      // @ts-ignore ts-migrate(2345) FIXME: Argument of type '{ address_pool_gap: number; dele... Remove this comment to see the full error message
      return _createWalletFromServerData(wallet);
    } catch (error) {
      logger.error('AdaApi::restoreLegacyWallet error', {
        error,
      });
      throw new ApiError(error)
        .set('forbiddenMnemonic')
        .where('message', 'JSONValidationFailed')
        .inc(
          'diagnostic.validationError',
          'Forbidden Mnemonic: an example Mnemonic has been submitted'
        )
        .set('forbiddenMnemonic')
        .where('code', 'invalid_restoration_parameters')
        .result();
    }
  };
  restoreByronRandomWallet = async (
    request: RestoreLegacyWalletRequest
  ): Promise<Wallet> => {
    logger.debug('AdaApi::restoreByronRandomWallet called', {
      parameters: filterLogData(request),
    });
    const { recoveryPhrase, walletName, spendingPassword } = request;
    const walletInitData = {
      name: walletName,
      mnemonic_sentence: recoveryPhrase,
      passphrase: spendingPassword,
    };
    const type = WALLET_BYRON_KINDS.RANDOM;

    try {
      const legacyWallet: LegacyAdaWallet = await restoreByronWallet(
        this.config,
        {
          walletInitData,
        },
        type
      );
      // Generate address for the newly restored Byron wallet
      const { id: walletId } = legacyWallet;
      const address: Address = await createByronWalletAddress(this.config, {
        passphrase: spendingPassword,
        walletId,
      });
      logger.debug('AdaApi::createAddress (Byron) success', {
        address,
      });
      const extraLegacyWalletProps = {
        address_pool_gap: 0,
        single_address_mode: false,
        // Not needed for legacy wallets
        delegation: {
          active: {
            status: WalletDelegationStatuses.NOT_DELEGATING,
          },
        },
        isLegacy: true,
      };
      const wallet = { ...legacyWallet, ...extraLegacyWalletProps };
      logger.debug('AdaApi::restoreByronRandomWallet success', {
        wallet,
      });
      // @ts-ignore ts-migrate(2345) FIXME: Argument of type '{ address_pool_gap: number; dele... Remove this comment to see the full error message
      return _createWalletFromServerData(wallet);
    } catch (error) {
      logger.error('AdaApi::restoreByronRandomWallet error', {
        error,
      });
      throw new ApiError(error)
        .set('forbiddenMnemonic')
        .where('message', 'JSONValidationFailed')
        .inc(
          'diagnostic.validationError',
          'Forbidden Mnemonic: an example Mnemonic has been submitted'
        )
        .set('forbiddenMnemonic')
        .where('code', 'invalid_restoration_parameters')
        .result();
    }
  };
  restoreByronIcarusWallet = async (
    request: RestoreLegacyWalletRequest
  ): Promise<Wallet> => {
    logger.debug('AdaApi::restoreByronIcarusWallet called', {
      parameters: filterLogData(request),
    });
    const { recoveryPhrase, walletName, spendingPassword } = request;
    const walletInitData = {
      name: walletName,
      mnemonic_sentence: recoveryPhrase,
      passphrase: spendingPassword,
    };
    const type = WALLET_BYRON_KINDS.ICARUS;

    try {
      const legacyWallet: LegacyAdaWallet = await restoreByronWallet(
        this.config,
        {
          walletInitData,
        },
        type
      );
      const extraLegacyWalletProps = {
        address_pool_gap: 0,
        single_address_mode: false,
        // Not needed for legacy wallets
        delegation: {
          active: {
            status: WalletDelegationStatuses.NOT_DELEGATING,
          },
        },
        isLegacy: true,
      };
      const wallet = { ...legacyWallet, ...extraLegacyWalletProps };
      logger.debug('AdaApi::restoreByronIcarusWallet success', {
        wallet,
      });
      // @ts-ignore ts-migrate(2345) FIXME: Argument of type '{ address_pool_gap: number; dele... Remove this comment to see the full error message
      return _createWalletFromServerData(wallet);
    } catch (error) {
      logger.error('AdaApi::restoreByronIcarusWallet error', {
        error,
      });
      throw new ApiError(error)
        .set('forbiddenMnemonic')
        .where('message', 'JSONValidationFailed')
        .inc(
          'diagnostic.validationError',
          'Forbidden Mnemonic: an example Mnemonic has been submitted'
        )
        .set('forbiddenMnemonic')
        .where('code', 'invalid_restoration_parameters')
        .result();
    }
  };
  restoreByronTrezorWallet = async (
    request: RestoreLegacyWalletRequest
  ): Promise<Wallet> => {
    logger.debug('AdaApi::restoreByronTrezorWallet called', {
      parameters: filterLogData(request),
    });
    const { recoveryPhrase, walletName, spendingPassword } = request;
    const walletInitData = {
      name: walletName,
      mnemonic_sentence: recoveryPhrase,
      passphrase: spendingPassword,
    };
    const type = WALLET_BYRON_KINDS.TREZOR;

    try {
      const legacyWallet: LegacyAdaWallet = await restoreByronWallet(
        this.config,
        {
          walletInitData,
        },
        type
      );
      const extraLegacyWalletProps = {
        address_pool_gap: 0,
        single_address_mode: false,
        // Not needed for legacy wallets
        delegation: {
          active: {
            status: WalletDelegationStatuses.NOT_DELEGATING,
          },
        },
        isLegacy: true,
      };
      const wallet = { ...legacyWallet, ...extraLegacyWalletProps };
      logger.debug('AdaApi::restoreByronTrezorWallet success', {
        wallet,
      });
      // @ts-ignore ts-migrate(2345) FIXME: Argument of type '{ address_pool_gap: number; dele... Remove this comment to see the full error message
      return _createWalletFromServerData(wallet);
    } catch (error) {
      logger.error('AdaApi::restoreByronTrezorWallet error', {
        error,
      });
      throw new ApiError(error)
        .set('forbiddenMnemonic')
        .where('message', 'JSONValidationFailed')
        .inc(
          'diagnostic.validationError',
          'Forbidden Mnemonic: an example Mnemonic has been submitted'
        )
        .set('forbiddenMnemonic')
        .where('code', 'invalid_restoration_parameters')
        .result();
    }
  };
  restoreByronLedgerWallet = async (
    request: RestoreLegacyWalletRequest
  ): Promise<Wallet> => {
    logger.debug('AdaApi::restoreByronLedgerWallet called', {
      parameters: filterLogData(request),
    });
    const { recoveryPhrase, walletName, spendingPassword } = request;
    const walletInitData = {
      name: walletName,
      mnemonic_sentence: recoveryPhrase,
      passphrase: spendingPassword,
    };
    const type = WALLET_BYRON_KINDS.LEDGER;

    try {
      const legacyWallet: LegacyAdaWallet = await restoreByronWallet(
        this.config,
        {
          walletInitData,
        },
        type
      );
      const extraLegacyWalletProps = {
        address_pool_gap: 0,
        single_address_mode: false,
        // Not needed for legacy wallets
        delegation: {
          active: {
            status: WalletDelegationStatuses.NOT_DELEGATING,
          },
        },
        isLegacy: true,
      };
      const wallet = { ...legacyWallet, ...extraLegacyWalletProps };
      logger.debug('AdaApi::restoreByronLedgerWallet success', {
        wallet,
      });
      // @ts-ignore ts-migrate(2345) FIXME: Argument of type '{ address_pool_gap: number; delegation... Remove this comment to see the full error message
      return _createWalletFromServerData(wallet);
    } catch (error) {
      logger.error('AdaApi::restoreByronLedgerWallet error', {
        error,
      });
      throw new ApiError(error)
        .set('forbiddenMnemonic')
        .where('message', 'JSONValidationFailed')
        .inc(
          'diagnostic.validationError',
          'Forbidden Mnemonic: an example Mnemonic has been submitted'
        )
        .set('forbiddenMnemonic')
        .where('code', 'invalid_restoration_parameters')
        .result();
    }
  };
  restoreExportedByronWallet = async (
    request: RestoreExportedByronWalletRequest
  ): Promise<Wallet> => {
    logger.debug('AdaApi::restoreExportedByronWallet called', {
      name: request.name,
    });

    try {
      const legacyWallet: LegacyAdaWallet = await restoreExportedByronWallet(
        this.config,
        {
          walletInitData: request,
        }
      );
      const extraLegacyWalletProps = {
        address_pool_gap: 0,
        single_address_mode: false,
        // Not needed for legacy wallets
        delegation: {
          active: {
            status: WalletDelegationStatuses.NOT_DELEGATING,
          },
        },
        isLegacy: true,
      };
      const wallet = { ...legacyWallet, ...extraLegacyWalletProps };
      logger.debug('AdaApi::restoreExportedByronWallet success', {
        wallet,
      });
      // @ts-ignore ts-migrate(2345) FIXME: Argument of type '{ address_pool_gap: number; dele... Remove this comment to see the full error message
      return _createWalletFromServerData(wallet);
    } catch (error) {
      logger.error('AdaApi::restoreExportedByronWallet error', {
        error,
      });
      throw new ApiError(error);
    }
  };
  importWalletFromKey = async (
    request: ImportWalletFromKeyRequest
  ): Promise<Wallet> => {
    logger.debug('AdaApi::importWalletFromKey called', {
      parameters: filterLogData(request),
    });
    const { filePath, spendingPassword } = request;

    try {
      const importedWallet: AdaWallet = await importWalletAsKey(this.config, {
        filePath,
        spendingPassword: spendingPassword || '',
      });
      logger.debug('AdaApi::importWalletFromKey success', {
        importedWallet,
      });
      return _createWalletFromServerData(importedWallet);
    } catch (error) {
      logger.error('AdaApi::importWalletFromKey error', {
        error,
      });
      throw new ApiError(error)
        .set('walletAlreadyImported', true)
        .where('code', 'wallet_already_exists')
        .result('walletFileImportError');
    }
  };
  importWalletFromFile = async (
    request: ImportWalletFromFileRequest
  ): Promise<Wallet> => {
    logger.debug('AdaApi::importWalletFromFile called', {
      parameters: filterLogData(request),
    });
    const { filePath, spendingPassword } = request;
    const isKeyFile = filePath.split('.').pop().toLowerCase() === 'key';

    try {
      const importedWallet: AdaWallet = isKeyFile
        ? await importWalletAsKey(this.config, {
            filePath,
            spendingPassword,
          })
        : await importWalletAsJSON(this.config, filePath);
      logger.debug('AdaApi::importWalletFromFile success', {
        importedWallet,
      });
      return _createWalletFromServerData(importedWallet);
    } catch (error) {
      logger.error('AdaApi::importWalletFromFile error', {
        error,
      });
      throw new ApiError(error)
        .set('walletAlreadyImported', true)
        .where('code', 'wallet_already_exists')
        .result('walletFileImportError');
    }
  };
  _withHardwareWalletData = async (wallet: AdaWallet): Promise<AdaWallet> => {
    // Single-wallet responses omit the hardware flag, just like wallet lists.
    // Keep the saved pairing even when the device is disconnected.
    const hwLocalData =
      await global.daedalus.api.localStorage.getHardwareWalletsLocalData();
    const device = hwLocalData[wallet.id]?.device;
    return {
      ...wallet,
      isHardwareWallet: !!device && size(device) > 0,
    };
  };
  updateWallet = async (request: UpdateWalletRequest): Promise<Wallet> => {
    logger.debug('AdaApi::updateWallet called', {
      parameters: filterLogData(request),
    });
    const { walletId, isLegacy } = request;

    try {
      let wallet: AdaWallet;

      if (request.isLegacy === true) {
        const response = await updateByronWallet(this.config, {
          walletId,
          name: request.name,
        });
        wallet = {
          ...response,
          address_pool_gap: 0,
          single_address_mode: false,
          // Not needed for legacy wallets
          delegation: {
            active: {
              status: WalletDelegationStatuses.NOT_DELEGATING,
            },
          },
          isLegacy: true,
        };
      } else {
        wallet = await updateWallet(this.config, {
          walletId,
          name: request.name,
          singleAddressMode: request.singleAddressMode,
        });
        wallet = await this._withHardwareWalletData(wallet);
      }

      logger.debug('AdaApi::updateWallet success', filterLogData({ wallet }));
      return _createWalletFromServerData(wallet);
    } catch (error) {
      logger.error('AdaApi::updateWallet error', {
        error,
      });
      throw new ApiError(error);
    }
  };
  updateSpendingPassword = async (
    request: UpdateSpendingPasswordRequest
  ): Promise<boolean> => {
    logger.debug('AdaApi::updateSpendingPassword called', {
      parameters: filterLogData(request),
    });
    const { walletId, oldPassword, newPassword, isLegacy } = request;

    try {
      if (isLegacy) {
        await updateByronSpendingPassword(this.config, {
          walletId,
          oldPassword,
          newPassword,
        });

        if (!oldPassword) {
          // Generate address for the Byron wallet for which password was set for the 1st time
          const address: Address = await createByronWalletAddress(this.config, {
            passphrase: newPassword,
            walletId,
          });
          logger.debug('AdaApi::createAddress (Byron) success', {
            address,
          });
        }
      } else {
        await updateSpendingPassword(this.config, {
          walletId,
          oldPassword,
          newPassword,
        });
      }

      logger.debug('AdaApi::updateSpendingPassword success');
      return true;
    } catch (error) {
      logger.error('AdaApi::updateSpendingPassword error', {
        error,
      });
      throw new ApiError(error)
        .set('wrongEncryptionPassphrase')
        .where('code', 'bad_request')
        .inc('message', 'passphrase is too short')
        .result();
    }
  };
  quitStakePool = async (
    request: QuitStakePoolRequest
  ): Promise<{ id: string }> => {
    logger.debug('AdaApi::quitStakePool called', {
      parameters: filterLogData(request),
    });
    const { walletId, passphrase } = request;

    try {
      let result: { id: string };

      try {
        result = await this.submitSoftwareTransaction({
          walletId,
          passphrase,
          data: {
            encoding: 'base16',
            delegations: [{ quit: { stake_key_index: '0H' } }],
            withdrawal: TransactionWithdrawal,
          },
        });
      } catch (constructError) {
        // Rewards too small for the wallet to withdraw are withdrawn by the quit route.
        if (constructError?.code !== 'non_null_rewards') throw constructError;
        result = await quitStakePool(this.config, { walletId, passphrase });
      }
      logger.debug('AdaApi::quitStakePool success', {
        result,
      });
      return result;
    } catch (error) {
      logger.error('AdaApi::quitStakePool error', {
        error,
      });
      throw new ApiError(error)
        .set('wrongEncryptionPassphrase')
        .where('code', 'bad_request')
        .inc('message', 'passphrase is too short')
        .result();
    }
  };
  getSmashSettings = async (): Promise<GetSmashSettingsApiResponse> => {
    logger.debug('AdaApi::getSmashSettings called');

    try {
      const { pool_metadata_source: poolMetadataSource } =
        await getSmashSettings(this.config);
      logger.debug('AdaApi::getSmashSettings success', {
        poolMetadataSource,
      });
      return poolMetadataSource;
    } catch (error) {
      logger.error('AdaApi::getSmashSettings error', {
        error,
      });
      throw new ApiError(error);
    }
  };
  checkSmashServerIsValid = async (url: string): Promise<boolean> => {
    logger.debug('AdaApi::checkSmashServerIsValid called', {
      parameters: {
        url,
      },
    });

    try {
      if (url === SMASH_SERVERS_LIST.direct.url) {
        return true;
      }

      const { health }: CheckSmashServerHealthApiResponse =
        await checkSmashServerHealth(this.config, url);
      const isValid = health === SMASH_SERVER_STATUSES.AVAILABLE;
      logger.debug('AdaApi::checkSmashServerIsValid success', {
        isValid,
      });
      return isValid;
    } catch (error) {
      logger.error('AdaApi::checkSmashServerIsValid error', {
        error,
      });
      throw new ApiError(error);
    }
  };
  updateSmashSettings = async (
    poolMetadataSource: PoolMetadataSource
  ): Promise<void> => {
    logger.debug('AdaApi::updateSmashSettings called', {
      parameters: {
        poolMetadataSource,
      },
    });

    try {
      const isSmashServerValid =
        await this.checkSmashServerIsValid(poolMetadataSource);

      if (!isSmashServerValid) {
        const error: ErrorType = {
          code: 'invalid_smash_server',
        };
        throw new ApiError(error);
      }

      await updateSmashSettings(this.config, poolMetadataSource);
      logger.debug('AdaApi::updateSmashSettings success', {
        poolMetadataSource,
      });
    } catch (error) {
      const id = get(error, 'id');
      const message = get(error, 'values.message');

      if (
        id === 'api.errors.GenericApiError' &&
        message ===
          'Error parsing query parameter url failed: URI must not contain a path/query/fragment.'
      ) {
        throw new ApiError({
          code: 'invalid_smash_server',
        });
      }

      logger.error('AdaApi::updateSmashSettings error', {
        error,
      });
      throw new ApiError(error);
    }
  };
  getRedeemItnRewardsFee = async (
    request: GetRedeemItnRewardsFeeRequest
  ): Promise<GetRedeemItnRewardsFeeResponse> => {
    const { address, wallet, recoveryPhrase: withdrawal } = request;
    const {
      id: walletId,
      amount: walletBalance,
      availableAmount,
      reward: rewardsBalance,
    } = wallet;
    const minRewardsReceiverBalance = new BigNumber(
      MIN_REWARDS_REDEMPTION_RECEIVER_BALANCE
    );
    // Amount is set to either wallet's balance in case balance is less than 3 ADA or 1 ADA in order to avoid min UTXO affecting transaction fees calculation
    const amount = walletBalance.isLessThan(
      minRewardsReceiverBalance.times(
        MIN_REWARDS_REDEMPTION_RECEIVER_BALANCE * 3
      )
    )
      ? formattedAmountToLovelace(walletBalance.toString())
      : REWARDS_REDEMPTION_FEE_CALCULATION_AMOUNT;
    const payload = {
      address,
      walletId,
      walletBalance,
      availableBalance: availableAmount.plus(rewardsBalance),
      rewardsBalance,
      amount,
      withdrawal,
      isLegacy: false,
    };

    try {
      const { fee } = await this.calculateTransactionFee(payload);
      logger.debug('AdaApi::getRedeemItnRewardsFee success', {
        fee,
      });
      return fee;
    } catch (error) {
      logger.error('AdaApi::getRedeemItnRewardsFee error', {
        error,
      });
      throw new ApiError(error);
    }
  };
  requestRedeemItnRewards = async (
    request: RequestRedeemItnRewardsRequest
  ): Promise<RequestRedeemItnRewardsResponse> => {
    const {
      address,
      walletId,
      spendingPassword: passphrase,
      recoveryPhrase: withdrawal,
    } = request;
    const amount = REWARDS_REDEMPTION_FEE_CALCULATION_AMOUNT;

    try {
      const data = {
        payments: [
          {
            address,
            amount: {
              quantity: amount,
              unit: WalletUnits.LOVELACE as const,
            },
          },
        ],
        passphrase,
        withdrawal,
      };
      const transaction = await createTransaction(this.config, {
        walletId,
        data,
      });

      const response = _createRedeemItnRewardsFromServerData(transaction);

      logger.debug('AdaApi::requestRedeemItnRewards success', {
        response,
      });
      return response;
    } catch (error) {
      logger.error('AdaApi::requestRedeemItnRewards error', {
        error,
      });
      throw new ApiError(error);
    }
  };
  exportWalletToFile = async (
    request: ExportWalletToFileRequest
  ): Promise<[]> => {
    const { walletId, filePath } = request;
    logger.debug('AdaApi::exportWalletToFile called', {
      parameters: filterLogData(request),
    });

    try {
      const response: [] = await exportWalletAsJSON(this.config, {
        walletId,
        filePath,
      });
      logger.debug('AdaApi::exportWalletToFile success', {
        response,
      });
      return response;
    } catch (error) {
      logger.error('AdaApi::exportWalletToFile error', {
        error,
      });
      throw new ApiError(error);
    }
  };
  getWalletUtxos = async (
    request: GetWalletUtxosRequest
  ): Promise<WalletUtxos> => {
    const { walletId, isLegacy } = request;
    logger.debug('AdaApi::getWalletUtxos called', {
      parameters: filterLogData(request),
    });

    try {
      let response: WalletUtxos;

      if (isLegacy) {
        response = await getByronWalletUtxos(this.config, {
          walletId,
        });
      } else {
        response = await getWalletUtxos(this.config, {
          walletId,
        });
      }

      logger.debug('AdaApi::getWalletUtxos success', {
        response,
      });
      return response;
    } catch (error) {
      logger.error('AdaApi::getWalletUtxos error', {
        error,
      });
      throw new ApiError(error);
    }
  };
  transferFundsCalculateFee = async (
    request: TransferFundsCalculateFeeRequest
  ): Promise<TransferFundsCalculateFeeResponse> => {
    const { sourceWalletId } = request;
    logger.debug('AdaApi::transferFundsCalculateFee called', {
      parameters: {
        sourceWalletId,
      },
    });

    try {
      const response: TransferFundsCalculateFeeApiResponse =
        await transferFundsCalculateFee(this.config, {
          sourceWalletId,
        });
      logger.debug('AdaApi::transferFundsCalculateFee success', {
        response,
      });
      return _createMigrationFeeFromServerData(response);
    } catch (error) {
      logger.error('AdaApi::transferFundsCalculateFee error', {
        error,
      });
      throw new ApiError(error);
    }
  };
  transferFunds = async (
    request: TransferFundsRequest
  ): Promise<TransferFundsResponse> => {
    const { sourceWalletId, targetWalletAddresses, passphrase } = request;
    logger.debug('AdaApi::transferFunds called', {
      parameters: {
        sourceWalletId,
        targetWalletAddresses,
      },
    });

    if (!targetWalletAddresses) {
      throw new ApiError({
        code: 'no_such_wallet',
        message: 'Target wallet does not exist',
      }).result();
    }

    try {
      const response: TransferFundsResponse = await transferFunds(this.config, {
        sourceWalletId,
        targetWalletAddresses,
        passphrase,
      });
      logger.debug('AdaApi::transferFunds success', {
        response,
      });
      return response;
    } catch (error) {
      logger.error('AdaApi::transferFunds error', {
        error,
      });
      throw new ApiError(error)
        .set('wrongEncryptionPassphrase')
        .where('code', 'bad_request')
        .inc('message', 'passphrase is too short')
        .result();
    }
  };
  listDReps = async (): Promise<ApiDRepInfo[]> => {
    logger.debug('AdaApi::listDReps called');
    try {
      const dreps = await listDReps(this.config);
      logger.debug('AdaApi::listDReps success', { count: dreps.length });
      return dreps;
    } catch (error) {
      logger.error('AdaApi::listDReps error', { error });
      throw error;
    }
  };
  getDRep = async (drepId: string): Promise<ApiDRepInfo> => {
    logger.debug('AdaApi::getDRep called');
    try {
      const drep = await getDRep(drepId, this.config);
      logger.debug('AdaApi::getDRep success');
      return drep;
    } catch (error) {
      logger.error('AdaApi::getDRep error', { error });
      throw error;
    }
  };

  getDRepSummary = async (): Promise<ApiDRepSummary> => {
    logger.debug('AdaApi::getDRepSummary called');
    try {
      const summary = await getDRepSummary(this.config);
      logger.debug('AdaApi::getDRepSummary success');
      return summary;
    } catch (error) {
      logger.error('AdaApi::getDRepSummary error', { error });
      throw error;
    }
  };
  getStakePools = async (stake = 0): Promise<Array<StakePool>> => {
    logger.debug('AdaApi::getStakePools called', {
      parameters: {
        stake,
      },
    });

    try {
      const response: AdaApiStakePools = await getStakePools(
        this.config,
        stake
      );
      const stakePools = response
        .filter(
          (stakePool: AdaApiStakePool) =>
            !!stakePool?.metadata &&
            !stakePool?.flags?.includes('delisted') &&
            stakePool?.margin?.quantity < 100
        )
        .map(_createStakePoolFromServerData);
      logger.debug('AdaApi::getStakePools success', {
        stakePoolsTotal: response.length,
        stakePoolsWithMetadata: stakePools.length,
        unfilteredStakePools: response,
      });
      return stakePools;
    } catch (error) {
      logger.error('AdaApi::getStakePools error', {
        error,
      });
      throw new ApiError(error);
    }
  };
  testReset = async (): Promise<void> => {
    logger.debug('AdaApi::testReset called');

    try {
      const wallets = await this.getWallets();
      await Promise.all(
        wallets.map((wallet) =>
          this.deleteWallet({
            walletId: wallet.id,
            isLegacy: wallet.isLegacy,
            isHardwareWallet: wallet.isHardwareWallet,
          })
        )
      );
      logger.debug('AdaApi::testReset success');
    } catch (error) {
      logger.error('AdaApi::testReset error', {
        error,
      });
      throw new ApiError(error);
    }
  };
  getNetworkInfo = async (): Promise<GetNetworkInfoResponse> => {
    logger.debug('AdaApi::getNetworkInfo called');

    try {
      const networkInfo: NetworkInfoResponse = await getNetworkInfo(
        this.config
      );
      logger.debug('AdaApi::getNetworkInfo success', {
        networkInfo,
      });
      const {
        sync_progress: syncProgressRaw,
        node_tip: nodeTip,
        network_tip: networkTip,
        next_epoch: nextEpoch,
      } = networkInfo;
      const syncProgress =
        get(syncProgressRaw, 'status') === 'ready'
          ? 100
          : get(syncProgressRaw, 'progress.quantity', 0);
      const nextEpochNumber = get(nextEpoch, 'epoch_number', null);
      const nextEpochStartTime = get(nextEpoch, 'epoch_start_time', '');
      // extract relevant data before sending to NetworkStatusStore
      return {
        syncProgress,
        localTip: {
          epoch: get(nodeTip, 'epoch_number', 0),
          slot: get(nodeTip, 'slot_number', 0),
          absoluteSlotNumber: get(nodeTip, 'absolute_slot_number', 0),
        },
        networkTip: networkTip
          ? {
              epoch: get(networkTip, 'epoch_number', 0),
              slot: get(networkTip, 'slot_number', 0),
              absoluteSlotNumber: get(networkTip, 'absolute_slot_number', 0),
            }
          : null,
        nextEpoch: nextEpoch
          ? {
              // N+1 epoch
              epochNumber: nextEpochNumber,
              epochStart: nextEpochStartTime,
            }
          : null,
      };
    } catch (error) {
      logger.error('AdaApi::getNetworkInfo error', {
        error,
      });

      // Special Error case
      if (
        error.code === TlsCertificateNotValidError.API_ERROR ||
        error.code === 'EPROTO'
      ) {
        throw new TlsCertificateNotValidError();
      }

      throw new ApiError(error);
    }
  };
  // @ts-ignore ts-migrate(2583) FIXME: Cannot find name 'Promise'. Do you need to change ... Remove this comment to see the full error message
  getNetworkClock = async (
    isForceCheck: boolean
  ): Promise<GetNetworkClockResponse> => {
    logger.debug('AdaApi::getNetworkClock called', {
      isForceCheck,
    });

    try {
      const networkClock: NetworkClockResponse = await getNetworkClock(
        this.config,
        isForceCheck
      );
      logger.debug('AdaApi::getNetworkClock success', {
        networkClock,
        isForceCheck,
      });
      return {
        status: networkClock.status,
        offset: get(networkClock, 'offset.quantity', null),
      };
    } catch (error) {
      logger.error('AdaApi::getNetworkClock error', {
        error,
        isForceCheck,
      });
      throw new ApiError(error);
    }
  };
  // @ts-ignore ts-migrate(2583) FIXME: Cannot find name 'Promise'. Do you need to change ... Remove this comment to see the full error message
  getNetworkParameters = async (): Promise<GetNetworkParametersResponse> => {
    // @ts-ignore ts-migrate(2554) FIXME: Expected 2 arguments, but got 1.
    logger.debug('AdaApi::getNetworkParameters called');

    try {
      const networkParameters: GetNetworkParametersApiResponse =
        await getNetworkParameters(this.config);
      logger.debug('AdaApi::getNetworkParameters success', {
        networkParameters,
      });
      const {
        genesis_block_hash: genesisBlockHash,
        blockchain_start_time,
        // eslint-disable-line
        slot_length: slotLength,
        epoch_length: epochLength,
        security_parameter: securityParameter,
        active_slot_coefficient: activeSlotCoefficient,
        decentralization_level: decentralizationLevel,
        desired_pool_number: desiredPoolNumber,
        minimum_utxo_value: minimumUtxoValue,
        maximum_block_body_size: maximumBlockBodySize,
        eras,
      } = networkParameters;
      const blockchainStartTime = moment(blockchain_start_time).valueOf();
      return {
        genesisBlockHash,
        blockchainStartTime,
        slotLength,
        epochLength,
        securityParameter,
        activeSlotCoefficient,
        decentralizationLevel,
        desiredPoolNumber,
        minimumUtxoValue,
        maximumBlockBodySize,
        eras,
      };
    } catch (error) {
      logger.error('AdaApi::getNetworkParameters error', {
        error,
      });
      throw new ApiError(error);
    }
  };
  getNews = async (): Promise<GetNewsResponse> => {
    logger.debug('AdaApi::getNews called');
    // Fetch news json
    let rawNews: string;
    let news: GetNewsResponse;

    try {
      rawNews = await getNews();
      news = JSON.parse(rawNews);
    } catch (error) {
      logger.error('AdaApi::getNews error', {
        url: newsUrl,
        error: error instanceof Error ? error.message : String(error),
      });
      throw error;
    }

    // Fetch news verification hash
    let newsHash: string;
    let expectedNewsHash: string;

    try {
      newsHash = await getSHA256HexForString(rawNews);
      expectedNewsHash = await getNewsHash(news.updatedAt);
    } catch (error) {
      logger.error('AdaApi::getNews (hash) error', {
        updatedAt: news.updatedAt,
        error: error instanceof Error ? error.message : String(error),
      });
      throw error;
    }

    if (newsHash !== expectedNewsHash) {
      logger.error('AdaApi::getNews hash mismatch', {
        updatedAt: news.updatedAt,
        localHash: newsHash,
        remoteHash: expectedNewsHash,
      });
      throw new Error('Newsfeed could not be verified');
    }

    logger.debug('AdaApi::getNews success', {
      updatedAt: news.updatedAt,
      items: news.items.length,
    });
    return news;
  };
  calculateDelegationFee = async (
    request: GetDelegationFeeRequest
  ): Promise<DelegationCalculateFeeResponse> => {
    logger.debug('AdaApi::calculateDelegationFee called', {
      parameters: filterLogData(request),
    });

    try {
      const response: TransactionFee = await getDelegationFee(this.config, {
        walletId: request.walletId,
      });
      logger.debug('AdaApi::calculateDelegationFee success', {
        response,
      });
      return _createDelegationFeeFromServerData(response);
    } catch (error) {
      logger.error('AdaApi::calculateDelegationFee error', {
        error,
      });
      throw new ApiError(error);
    }
  };
  joinStakePool = async (
    request: JoinStakePoolRequest
  ): Promise<{ id: string }> => {
    logger.debug('AdaApi::joinStakePool called', {
      parameters: filterLogData(request),
    });
    const { walletId, stakePoolId, passphrase, voteAbstain } = request;

    try {
      const response = await this.submitSoftwareTransaction({
        walletId,
        passphrase: passphrase || '',
        data: {
          encoding: 'base16',
          delegations: [{ join: { pool: stakePoolId, stake_key_index: '0H' } }],
          ...(voteAbstain ? { vote: 'abstain' } : {}),
        },
      });
      logger.debug('AdaApi::joinStakePool success', {
        stakePool: response,
      });
      return response;
    } catch (error) {
      logger.error('AdaApi::joinStakePool error', {
        error,
      });
      throw new ApiError(error)
        .set('wrongEncryptionPassphrase')
        .where('code', 'bad_request')
        .inc('message', 'passphrase is too short')
        .result();
    }
  };
  createWalletSignature = async (
    request: CreateWalletSignatureRequest
  ): Promise<Buffer> => {
    logger.debug('AdaApi::createWalletSignature called', {
      parameters: filterLogData(request),
    });
    const {
      walletId,
      role,
      index,
      passphrase,
      votingKey,
      stakeKey,
      addressHex,
      absoluteSlotNumber,
    } = request;

    try {
      const data = {
        passphrase,
        metadata: {
          [61284]: {
            map: [
              {
                k: {
                  int: 1,
                },
                v: {
                  bytes: votingKey,
                },
              },
              {
                k: {
                  int: 2,
                },
                v: {
                  bytes: stakeKey,
                },
              },
              {
                k: {
                  int: 3,
                },
                v: {
                  bytes: addressHex,
                },
              },
              {
                k: {
                  int: 4,
                },
                v: {
                  int: absoluteSlotNumber,
                },
              },
            ],
          },
        },
      };
      const response = await createWalletSignature(this.config, {
        walletId,
        role,
        index,
        data,
      });
      logger.debug('AdaApi::createWalletSignature success', {
        response,
      });
      return response;
    } catch (error) {
      logger.error('AdaApi::createWalletSignature error', {
        error,
      });
      throw new ApiError(error);
    }
  };

  delegateVotes = async ({
    dRepId,
    passphrase,
    walletId,
  }: DelegateVotesParams): Promise<{ id: string }> => {
    try {
      // No `withdrawal: 'self'`: with `vote` the wallet drops the certificate.
      return await this.submitSoftwareTransaction({
        walletId,
        passphrase,
        data: { encoding: 'base16', vote: dRepId },
      });
    } catch (error) {
      throw new ApiError(error).result();
    }
  };

  createVotingRegistrationTransaction = async (
    request: CreateVotingRegistrationRequest
  ): Promise<WalletTransaction | { id: string }> => {
    logger.debug('AdaApi::createVotingRegistrationTransaction called', {
      parameters: filterLogData(request),
    });
    const {
      walletId,
      address,
      addressHex,
      amount,
      passphrase,
      votingKey,
      stakeKey,
      signature,
      absoluteSlotNumber,
    } = request;

    try {
      const data = {
        payments: [
          {
            address,
            amount: {
              quantity: amount,
              unit: WalletUnits.LOVELACE as const,
            },
          },
        ],
        passphrase,
        metadata: {
          [61284]: {
            map: [
              {
                k: {
                  int: 1,
                },
                v: {
                  bytes: votingKey,
                },
              },
              {
                k: {
                  int: 2,
                },
                v: {
                  bytes: stakeKey,
                },
              },
              {
                k: {
                  int: 3,
                },
                v: {
                  bytes: addressHex,
                },
              },
              {
                k: {
                  int: 4,
                },
                v: {
                  int: absoluteSlotNumber,
                },
              },
            ],
          },
          [61285]: {
            map: [
              {
                k: {
                  int: 1,
                },
                v: {
                  bytes: signature,
                },
              },
            ],
          },
        },
      };
      if (!global.cip30Enabled) {
        const { passphrase: spendingPassword, ...constructData } = data;
        const submitted = await this.submitSoftwareTransaction({
          walletId,
          passphrase: spendingPassword,
          data: { encoding: 'base16', ...constructData },
        });
        logger.debug('AdaApi::createVotingRegistrationTransaction success', {
          transaction: submitted,
        });
        return submitted;
      }
      const response: Transaction = await createTransaction(this.config, {
        walletId,
        data: { ...data },
      });
      logger.debug('AdaApi::createVotingRegistrationTransaction success', {
        transaction: response,
      });
      return _createTransactionFromServerData(response);
    } catch (error) {
      logger.error('AdaApi::createVotingRegistrationTransaction error', {
        error,
      });
      throw new ApiError(error)
        .set('wrongEncryptionPassphrase')
        .where('code', 'bad_request')
        .inc('message', 'passphrase is too short')
        .set('transactionIsTooBig', true)
        .where('code', 'transaction_is_too_big')
        .result();
    }
  };
  // No implementation here but can be overwritten
  setLocalTimeDifference: (...args: Array<any>) => any;
  setSyncProgress: (...args: Array<any>) => any;
  setFaultyNodeSettingsApi: boolean;
  resetTestOverrides: (...args: Array<any>) => any;
  // Newsfeed testing utility
  setTestingNewsFeed: (testingNewsFeedData: GetNewsResponse) => void;
  setTestingStakePools: (testingStakePoolsData: Array<StakePoolProps>) => void;
  setTestingWallets: (testingWalletsData: Array<WalletProps>) => void;
  setTestingWallet: (
    testingWalletData: Record<string, any>,
    walletIndex?: number
  ) => void;
  // Stake pools testing utility
  setFakeStakePoolsJsonForTesting: (
    fakeStakePoolsJson: Array<StakePool>
  ) => void;
  setStakePoolsFetchingFailed: () => void;
  getCatalystFund = async (): Promise<CatalystFund> => {
    logger.debug('AdaApi::getCatalystFund called', {});

    try {
      const catalystFund = await getCatalystFund();

      logger.debug('AdaApi::getCatalystFund success', {
        catalystFund,
      });

      const fundNumber =
        Number(catalystFund.fund_name?.match(/\d+/)?.[0]) ||
        catalystFund.id + 1;

      return {
        current: {
          number: fundNumber,
          startTime: new Date(catalystFund.fund_start_time),
          endTime: new Date(catalystFund.fund_end_time),
          resultsTime: new Date(
            catalystFund.chain_vote_plans?.[0]?.chain_committee_end_time
          ),
          registrationSnapshotTime: new Date(
            catalystFund.registration_snapshot_time
          ),
        },
        next: {
          number: fundNumber + 1,
          startTime: new Date(catalystFund.next_fund_start_time),
          registrationSnapshotTime: new Date(
            catalystFund.next_registration_snapshot_time
          ),
        },
      };
    } catch (error) {
      logger.error('AdaApi::getCatalystFund error', {
        error,
      });
    }
  };
} // ========== TRANSFORM SERVER DATA INTO FRONTEND MODELS =========

const LOGGABLE_HRP_PATTERN = /^[a-z_]{1,16}$/;

// Wire values for delegation.active.voting: 'abstain', 'no_confidence', or a
// bech32 DRep id. Unknown shapes degrade to null; the warning may carry a
// bounded HRP token only — never the raw id (sanitization floor).
const parseVoting = (voting: unknown): DRepDelegation | null => {
  if (voting == null || typeof voting !== 'string') return null;
  if (voting === 'abstain') return { kind: 'abstain' };
  if (voting === 'no_confidence') return { kind: 'no_confidence' };
  const drep = normalizeDRepIdentity(voting);
  if (drep === null) {
    const separatorIndex = voting.lastIndexOf('1');
    const hrp = separatorIndex > 0 ? voting.slice(0, separatorIndex) : '';
    logger.warn('AdaApi::parseVoting unrecognized voting target', {
      hrp: LOGGABLE_HRP_PATTERN.test(hrp) ? hrp : 'invalid',
    });
    return null;
  }
  return { kind: 'drep', drep, source: 'onchain' };
};

// The newest pending entry that speaks to the caller's concern. Entries are
// ranked by the epoch they activate in rather than by array position, because a
// pending stake change and a pending vote change are independent and either can
// be appended last. Entries with no epoch rank below every dated entry, and
// ties resolve to the later array position.
const findLatestPendingDelegation = (
  entries: Array<WalletNextDelegation>,
  carries: (status: unknown) => boolean
): WalletNextDelegation | null => {
  let latest: WalletNextDelegation | null = null;
  let latestEpoch = -Infinity;

  entries.forEach((entry) => {
    if (!carries(get(entry, 'status', null))) return;
    const epoch = get(entry, ['changes_at', 'epoch_number'], null);
    const rank = typeof epoch === 'number' ? epoch : -Infinity;
    if (rank >= latestEpoch) {
      latestEpoch = rank;
      latest = entry;
    }
  });

  return latest;
};

export const _createWalletFromServerData = action(
  'AdaApi::_createWalletFromServerData',
  (wallet: AdaWallet) => {
    const {
      id: rawWalletId,
      address_pool_gap: addressPoolGap,
      single_address_mode: singleAddressMode,
      balance,
      name,
      assets,
      passphrase,
      delegation,
      state: syncState,
      isLegacy = false,
      discovery,
      isHardwareWallet = false,
    } = wallet;
    if (
      global.cip30Enabled &&
      !isLegacy &&
      typeof singleAddressMode !== 'boolean'
    )
      throw new ApiError({
        code: 'wallet_internal_error',
        message:
          'Missing or invalid single_address_mode in Shelley wallet response',
      });
    const id = isLegacy ? getLegacyWalletId(rawWalletId) : rawWalletId;
    const passphraseLastUpdatedAt = get(passphrase, 'last_updated_at', null);
    const walletTotalAmount =
      balance.total.unit === WalletUnits.LOVELACE
        ? new BigNumber(balance.total.quantity.toString()).dividedBy(
            LOVELACES_PER_ADA
          )
        : new BigNumber(balance.total.quantity.toString());
    const walletAvailableAmount =
      balance.available.unit === WalletUnits.LOVELACE
        ? new BigNumber(balance.available.quantity.toString()).dividedBy(
            LOVELACES_PER_ADA
          )
        : new BigNumber(balance.available.quantity.toString());
    let walletRewardAmount = new BigNumber(0);

    if (!isLegacy) {
      walletRewardAmount =
        balance.reward.unit === WalletUnits.LOVELACE
          ? new BigNumber(balance.reward.quantity.toString()).dividedBy(
              LOVELACES_PER_ADA
            )
          : new BigNumber(balance.reward.quantity.toString());
    }

    // Current (Active)
    const active = get(delegation, 'active', null);
    const target = get(active, 'target', null);
    const status = get(active, 'status', null);
    const delegationStakePoolStatus = isLegacy ? null : status;
    // A voting-only status never carries a stake-pool target; active.target
    // must never be surfaced as a pool id in that state. The same rule governs
    // the pending entries below, so both branches share these two predicates.
    let delegatedStakePoolId: string | null = null;
    let votingTarget: DRepDelegation | null = null;
    if (!isLegacy) {
      delegatedStakePoolId = carriesStakeTarget(status) ? target : null;
      votingTarget = carriesVoting(status)
        ? parseVoting(get(active, 'voting', null))
        : null;
    }
    // Last
    const next = get(delegation, 'next', null);
    const pendingDelegationEntries = Array.isArray(next) ? next : [];
    // Stake and voting are resolved independently: a pending vote delegation
    // carries no stake-pool target, so reading the array's final entry alone
    // would erase the pool the wallet is still delegating to.
    const latestPendingStakePool = findLatestPendingDelegation(
      pendingDelegationEntries,
      carriesStakeTarget
    );
    const latestPendingVoting = findLatestPendingDelegation(
      pendingDelegationEntries,
      carriesVoting
    );
    // If a pending voting delegation exists (epoch not yet activated), prefer it
    // over the active one so the user sees their most-recently chosen DRep.
    if (!isLegacy && latestPendingVoting) {
      const pendingVoting = parseVoting(
        get(latestPendingVoting, 'voting', null)
      );
      if (pendingVoting !== null) {
        votingTarget = pendingVoting;
      }
    }
    const lastDelegatedStakePoolId = isLegacy
      ? null
      : get(latestPendingStakePool, 'target', null);
    const lastDelegationStakePoolStatus = isLegacy
      ? null
      : get(latestPendingStakePool, 'status', null);
    // Mapping asset items from server data
    const walletAssets = {
      available: assets.available.map((item) => {
        const { policy_id: policyId, asset_name: assetName, quantity } = item;
        const uniqueId = `${policyId}${assetName}`;
        return {
          uniqueId,
          policyId,
          assetName,
          assetNameASCII: hexToString(assetName),
          quantity: new BigNumber(quantity.toString()),
        };
      }),
      total: assets.total.map((item) => {
        const { policy_id: policyId, asset_name: assetName, quantity } = item;
        const uniqueId = `${policyId}${assetName}`;
        return {
          uniqueId,
          policyId,
          assetName,
          assetNameASCII: hexToString(assetName),
          quantity: new BigNumber(quantity.toString()),
        };
      }),
    };
    return new Wallet({
      id,
      addressPoolGap,
      singleAddressMode:
        global.cip30Enabled && !isLegacy ? singleAddressMode === true : false,
      name,
      amount: walletTotalAmount,
      availableAmount: walletAvailableAmount,
      reward: walletRewardAmount,
      assets: walletAssets,
      passwordUpdateDate:
        passphraseLastUpdatedAt && new Date(passphraseLastUpdatedAt),
      hasPassword: isHardwareWallet || passphraseLastUpdatedAt !== null,
      // For HW set that wallet has password
      syncState,
      isLegacy,
      isHardwareWallet,
      delegatedStakePoolId,
      delegationStakePoolStatus,
      lastDelegatedStakePoolId,
      lastDelegationStakePoolStatus,
      pendingDelegations: next,
      votingTarget,
      discovery,
    });
  }
);

const _createAddressFromServerData = action(
  'AdaApi::_createAddressFromServerData',
  (address: Address) => {
    const { id, state, derivation_path: derivationPath } = address;
    return new WalletAddress({
      id,
      used: state === 'used',
      spendingPath: derivationPathToAddressPath(derivationPath), // E.g. "1852'/1815'/0'/0/19",
    });
  }
);

export const _conditionToTxState = (condition: string) => {
  if (!global.cip30Enabled) {
    if (condition === 'pending') return TransactionStates.PENDING;
    if (condition === 'expired') return TransactionStates.EXPIRED;
    return TransactionStates.OK;
  }
  switch (condition) {
    case 'pending':
      return TransactionStates.PENDING;
    case 'in_ledger':
      return TransactionStates.OK;
    case 'expired':
      return TransactionStates.EXPIRED;
    case 'failed':
      return TransactionStates.FAILED;
    default:
      return TransactionStates.SUBMISSION_UNKNOWN;
  }
};

export const _createTransactionFromServerData = action(
  'AdaApi::_createTransactionFromServerData',
  (data: Transaction) => {
    const {
      id,
      amount,
      fee,
      deposit_taken: deposit,
      inserted_at: insertedAt,
      pending_since: pendingSince,
      depth,
      direction,
      inputs,
      outputs,
      withdrawals,
      direct_deposits: declaredDeposits = [],
      script_validity: scriptValidity,
      status,
      metadata,
      certificates = [],
    } = data;

    const state = _conditionToTxState(status);
    // The wallet lists what a transaction declares. One that failed script
    // validation makes none of those deposits.
    const directDeposits = scriptValidity === 'invalid' ? [] : declaredDeposits;

    const stateInfo =
      state === TransactionStates.PENDING ? pendingSince : insertedAt;
    const date = get(stateInfo, 'time');
    const slotNumber = get(stateInfo, ['block', 'slot_number'], null);
    const epochNumber = get(stateInfo, ['block', 'epoch_number'], null);
    const confirmations = get(depth, 'quantity', 0);
    // Mapping asset items from server data
    const outputAssets = flatten(
      outputs.map(({ assets, address }) =>
        assets ? assets.map((asset) => ({ ...asset, address })) : []
      )
    );
    const transactionAssets = map(
      outputAssets,
      ({ policy_id: policyId, asset_name: assetName, quantity, address }) => ({
        policyId,
        assetName,
        quantity: new BigNumber(quantity.toString()),
        address,
      })
    );

    const isVoteTx = certificates.find(
      (c) => c.certificate_type === 'cast_vote'
    );
    const otherTxType =
      direction === 'outgoing'
        ? TransactionTypes.EXPEND
        : TransactionTypes.INCOME;

    return new WalletTransaction({
      id,
      confirmations,
      slotNumber,
      epochNumber,
      title: direction === 'outgoing' ? 'Ada sent' : 'Ada received',
      type: isVoteTx ? TransactionTypes.VOTE : otherTxType,
      amount: new BigNumber(
        direction === 'outgoing'
          ? `-${amount.quantity.toString()}`
          : amount.quantity.toString()
      ).dividedBy(LOVELACES_PER_ADA),
      fee: new BigNumber(fee.quantity.toString()).dividedBy(LOVELACES_PER_ADA),
      deposit: new BigNumber(deposit.quantity.toString()).dividedBy(
        LOVELACES_PER_ADA
      ),
      // @ts-ignore ts-migrate(2322) FIXME: Type '{ policyId: string; assetName: string; quant... Remove this comment to see the full error message
      assets: transactionAssets,
      // @ts-ignore ts-migrate(2345) FIXME: Argument of type 'Date' is not assignable to param... Remove this comment to see the full error message
      date: utcStringToDate(date),
      description: '',
      addresses: {
        from: inputs.map(({ address }) => address || null),
        to: outputs.map(({ address }) => address),
        withdrawals: withdrawals.map(({ stake_address: address }) => address),
      },
      directDeposits: directDeposits.map(
        ({ stake_address: stakeAddress, amount: deposited, ours, level }) => ({
          stakeAddress,
          amount: new BigNumber(deposited.quantity.toString()).dividedBy(
            LOVELACES_PER_ADA
          ),
          ours,
          ...(level === 'top'
            ? {}
            : { subTransactionId: level.sub_transaction }),
        })
      ),
      state,
      metadata,
      amountIsKnown: true,
      hasCertificates: certificates.length > 0,
      hasOnlyAda:
        inputs.length > 0 &&
        outputs.length > 0 &&
        inputs.every(({ assets }) => !assets || assets.length === 0) &&
        outputs.every(({ assets }) => !assets || assets.length === 0),
      ...(global.isDojo && state === TransactionStates.OK
        ? { blockHeight: get(insertedAt, ['height', 'quantity']) }
        : {}),
    });
  }
);

const _createAssetFromServerData = action(
  'AdaApi::_createAssetFromServerData',
  (
    data: ApiAsset,
    localData: AssetLocalData,
    storedAssetMetadata: StoredAssetMetadata
  ) => {
    const {
      policy_id: policyId,
      asset_name: assetName,
      fingerprint,
      metadata,
    } = data;
    const uniqueId = `${policyId}${assetName}`;
    const storedMetadata = storedAssetMetadata[uniqueId];
    const { decimals } = localData;
    const { decimals: recommendedDecimals = null } =
      metadata || storedMetadata || {};

    if (metadata) {
      storedAssetMetadata[uniqueId] = metadata;
    }

    return new Asset({
      policyId,
      assetName,
      fingerprint,
      metadata: metadata || storedMetadata,
      decimals,
      recommendedDecimals,
      uniqueId,
    });
  }
);

const _createTransactionFeeFromServerData = action(
  'AdaApi::_createTransactionFeeFromServerData',
  (data: TransactionFee) => {
    const feeAmount = get(data, ['estimated_max', 'quantity'], 0);
    const minimumAdaAmount = get(data, 'minimum_coins.[0].quantity', 0);
    const fee = new BigNumber(feeAmount.toString()).dividedBy(
      LOVELACES_PER_ADA
    );
    const minimumAda = new BigNumber(minimumAdaAmount.toString()).dividedBy(
      LOVELACES_PER_ADA
    );
    return {
      fee,
      minimumAda,
    };
  }
);

const _createMigrationFeeFromServerData = action(
  'AdaApi::_createMigrationFeeFromServerData',
  (data: TransferFundsCalculateFeeApiResponse) => {
    const { quantity: feeAmount = 0 } = data.migration_cost;
    const fee = new BigNumber(feeAmount.toString()).dividedBy(
      LOVELACES_PER_ADA
    );
    const { quantity: leftoversAmount = 0 } = data.leftovers;
    const leftovers = new BigNumber(leftoversAmount.toString()).dividedBy(
      LOVELACES_PER_ADA
    );
    return {
      fee,
      leftovers,
    };
  }
);

const _createDelegationFeeFromServerData = action(
  'AdaApi::_createDelegationFeeFromServerData',
  (data: TransactionFee) => {
    const fee = new BigNumber(
      get(data, ['estimated_max', 'quantity'], 0).toString()
    ).dividedBy(LOVELACES_PER_ADA);
    const deposits = new BigNumber(
      get(data, ['deposit', 'quantity'], 0).toString()
    ).dividedBy(LOVELACES_PER_ADA);
    // @TODO Use api response data when api is ready
    const depositsReclaimed = new BigNumber(0);
    return {
      fee,
      deposits,
      depositsReclaimed,
    };
  }
);

const _createStakePoolFromServerData = action(
  'AdaApi::_createStakePoolFromServerData',
  (stakePool: AdaApiStakePool, index: number) => {
    const {
      id,
      metrics,
      cost,
      margin: profitMargin,
      metadata,
      pledge,
      retirement,
    } = stakePool;
    const {
      relative_stake: relativeStake,
      produced_blocks: producedBlocks,
      non_myopic_member_rewards: nonMyopicMemberRewards,
      saturation,
    } = metrics;
    // eslint-disable-line
    const { name, description = '', ticker, homepage } = metadata;
    const relativeStakePercentage = get(relativeStake, 'quantity', 0);
    const producedBlocksCount = get(producedBlocks, 'quantity', 0);
    const nonMyopicMemberRewardsQuantity = get(
      nonMyopicMemberRewards,
      'quantity',
      0
    );
    const costQuantity = get(cost, 'quantity', 0).toString();
    const pledgeQuantity = get(pledge, 'quantity', 0).toString();
    const profitMarginPercentage = get(profitMargin, 'quantity', 0);
    const retiringAt = get(retirement, 'epoch_start_time', null);
    return new StakePool({
      id,
      // @ts-ignore ts-migrate(2322) FIXME: Type 'number' is not assignable to type 'BigNumber... Remove this comment to see the full error message
      relativeStake: relativeStakePercentage,
      producedBlocks: producedBlocksCount,
      potentialRewards: new BigNumber(
        nonMyopicMemberRewardsQuantity.toString()
      ).dividedBy(LOVELACES_PER_ADA),
      nonMyopicMemberRewards: nonMyopicMemberRewardsQuantity,
      ticker,
      homepage,
      cost: new BigNumber(costQuantity.toString()).dividedBy(LOVELACES_PER_ADA),
      description,
      isCharity: false,
      name,
      pledge: new BigNumber(pledgeQuantity.toString()).dividedBy(
        LOVELACES_PER_ADA
      ),
      profitMargin: profitMarginPercentage,
      ranking: index + 1,
      retiring: retiringAt ? new Date(retiringAt) : null,
      saturation: saturation * 100,
    });
  }
);

const _createRedeemItnRewardsFromServerData = action(
  'AdaApi::_createRedeemItnRewardsFromServerData',
  (transaction: Transaction) => {
    const { quantity, unit } = get(transaction, 'withdrawals[0].amount');
    return unit === WalletUnits.LOVELACE
      ? new BigNumber(quantity.toString()).dividedBy(LOVELACES_PER_ADA)
      : new BigNumber(quantity.toString());
  }
);
