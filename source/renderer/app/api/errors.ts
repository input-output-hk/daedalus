import BigNumber from 'bignumber.js';
import get from 'lodash/get';
import { defineMessages } from 'react-intl';
import { LOVELACES_PER_ADA } from '../config/numbersConfig';
import ApiError, { ErrorType } from '../domains/ApiError';

export const messages = defineMessages({
  // common
  wrongEncryptionPassphrase: {
    id: 'api.errors.IncorrectPasswordError',
    defaultMessage: '!!!Incorrect wallet password.',
    description: '"Incorrect wallet password." error message.',
  },
  // wallets
  walletAlreadyExists: {
    id: 'api.errors.WalletAlreadyRestoredError',
    defaultMessage: '!!!Wallet you are trying to restore already exists.',
    description:
      '"Wallet you are trying to restore already exists." error message.',
  },
  forbiddenMnemonic: {
    id: 'api.errors.ForbiddenMnemonicError',
    defaultMessage:
      '!!!Invalid recovery phrase. Submitted recovery phrase is one of the example recovery phrases from the documentation and should not be used for wallets holding funds.',
    description:
      '"Forbidden Mnemonic: an example Mnemonic has been submitted." error message',
  },
  walletAlreadyImported: {
    id: 'api.errors.WalletAlreadyImportedError',
    defaultMessage: '!!!Wallet you are trying to import already exists.',
    description:
      '"Wallet you are trying to import already exists." error message.',
  },
  walletFileImportError: {
    id: 'api.errors.WalletFileImportError',
    defaultMessage:
      '!!!Wallet could not be imported, please make sure you are providing a correct file.',
    description:
      '"Wallet could not be imported, please make sure you are providing a correct file." error message.',
  },
  invalidMnemonic: {
    id: 'global.errors.invalidMnemonic',
    defaultMessage: '!!!Invalid phrase entered, please check.',
    description: 'Error message shown when invalid bip39 mnemonic was entered.',
  },
  walletInternalError: {
    id: 'api.errors.WalletInternalError',
    defaultMessage:
      '!!!The wallet service encountered an internal error. Please check your wallet logs and restart Daedalus.',
    description:
      'Error shown when cardano-wallet returns an unhandled internal error (HTTP 500).',
  },
  // transactions
  notEnoughMoney: {
    id: 'api.errors.NotEnoughMoneyToSendError',
    defaultMessage: '!!!Not enough money to make this transaction.',
    description: '"Not enough money to make this transaction." error message.',
  },
  canNotCalculateTransactionFees: {
    id: 'api.errors.CanNotCalculateTransactionFeesError',
    defaultMessage:
      '!!!Cannot calculate fees while there are pending transactions.',
    description:
      '"Cannot calculate fees while there are pending transactions." error message',
  },
  cannotCoverFee: {
    id: 'api.errors.NotEnoughFundsForTransactionFeesError',
    defaultMessage: '!!!Not enough ada for fees. Try sending a smaller amount.',
    description:
      '"Not enough ada for fees. Try sending a smaller amount." error message',
  },
  inputsDepleted: {
    id: 'api.errors.inputsDepleted',
    defaultMessage:
      '!!!Your wallet contains only reward funds. Please send at least one ADA to your wallet so that you can spend the funds.',
    description:
      '"Your wallet contains only reward funds. Please send at least one ADA to your wallet so that you can spend the funds." error message',
  },
  transactionIsTooBig: {
    id: 'api.errors.TooBigTransactionError',
    defaultMessage: '!!!Transaction too big due to too many inputs.',
    description: '"Transaction too big due to too many inputs." error message.',
  },
  notEnoughFundsForTransaction: {
    id: 'api.errors.NotEnoughFundsForTransactionError',
    defaultMessage: '!!!Not enough ada. Try sending a smaller amount.',
    description:
      '"Not enough ada . Try sending a smaller amount." error message',
  },
  invalidAddress: {
    id: 'api.errors.invalidAddress',
    defaultMessage: '!!!Please enter a valid address.',
    description: 'Error message shown when invalid address was entered.',
  },
  utxoTooSmall: {
    id: 'api.errors.utxoTooSmall',
    defaultMessage: '!!!Invalid transaction.',
    description: '"Invalid transaction." error message',
  },
  nothingToMigrate: {
    id: 'api.errors.nothingToMigrate',
    defaultMessage:
      '!!!Funds cannot be transferred from this wallet because it contains some unspent transaction outputs (UTXOs), with amounts of ada that are too small to be migrated.',
    description:
      '"Funds cannot be transferred from this wallet because it contains some unspent transaction outputs (UTXOs), with amounts of ada that are too small to be migrated." error message',
  },
  invalidSmashServer: {
    id: 'api.errors.invalidSmashServer',
    defaultMessage: '!!!This URL is not a valid SMASH server',
    description: '"This URL is not a valid SMASH server" error message',
  },
  cannotLeaveWalletEmpty: {
    id: 'api.errors.NotEnoughFundsForTransactionFeesErrorWithTokens',
    defaultMessage:
      '!!!Insufficient funds to support tokens. You need at least an additional {adaAmount} ADA in your wallet to process this transaction.',
    description:
      '"Balance after transaction would not leave enough ada in the wallet to support tokens remaining in wallet',
  },
  conwayWalletNotDelegatedToDRep: {
    id: 'api.errors.conwayWalletNotDelegatedToDRep',
    defaultMessage:
      '!!!Daedalus cannot process this transaction because staking rewards withdrawals are blocked. To unblock your rewards go to the <a href="#/governance/dashboard">Governance Center</a> and delegate your voting power.',
    description:
      'Error message shown when conway era wallet has staking rewards but has not participated in governance yet.',
  },
});

type Balances = {
  walletBalance: BigNumber;
  availableBalance: BigNumber;
  rewardsBalance: BigNumber;
};

const MINIMUM_ADA_MESSAGE_PATTERN =
  /(Expected min coin value: +)([0-9]+.[0-9]+)/;

// The minimum is read from the reply text when it is there, as before. A
// reply that carries it only in the structured `info` object (a quantity in
// lovelace) is converted to ada with the same six decimals the text uses.
const getMinimumAda = (error: ErrorType) => {
  const fromMessage = get(MINIMUM_ADA_MESSAGE_PATTERN.exec(error.message), 2);
  if (fromMessage) return fromMessage;
  const quantity = get(error, [
    'info',
    'tx_output_lovelace_required_minimum',
    'quantity',
  ]);
  if (typeof quantity === 'number' || typeof quantity === 'string') {
    const lovelace = new BigNumber(quantity);
    if (lovelace.isFinite() && lovelace.gt(0)) {
      return lovelace.dividedBy(LOVELACES_PER_ADA).toFixed(6);
    }
  }
  return 0;
};

export const handleNotEnoughMoneyError = (
  error: ErrorType,
  balance: Balances
) => {
  let notEnoughMoneyError;

  const { walletBalance, availableBalance, rewardsBalance } = balance;

  if (walletBalance.gt(availableBalance)) {
    // 1. Amount exceeds availableBalance due to pending transactions:
    // - walletBalance > availableBalance
    // = show "Cannot calculate fees while there are pending transactions."
    notEnoughMoneyError = 'canNotCalculateTransactionFees';
  } else if (
    !walletBalance.isZero() &&
    walletBalance.isEqualTo(rewardsBalance)
  ) {
    // 2. Wallet contains only rewards:
    // - walletBalance === rewardsBalance
    // = show "Cannot send from a wallet that contains only rewards balances."
    notEnoughMoneyError = 'inputsDepleted';
  } else {
    // 3. Amount exceeds walletBalance:
    // - walletBalance === availableBalance
    // = show "Not enough Ada. Try sending a smaller amount."
    notEnoughMoneyError = 'notEnoughFundsForTransaction';
  }

  // ApiError with logging showcase
  throw new ApiError(error, {
    // @ts-ignore ts-migrate(2322) FIXME: Type 'boolean' is not assignable to type 'Record<s... Remove this comment to see the full error message
    logError: true,
    msg: 'AdaApi::calculateTransactionFee error',
  })
    .set(notEnoughMoneyError, true)
    .where('code', 'not_enough_money')
    .set('utxoTooSmall', true, {
      minimumAda: getMinimumAda(error),
    })
    .where('code', 'utxo_too_small')
    .set('invalidAddress')
    .where('code', 'bad_request')
    .inc('message', 'Unable to decode Address')
    .set('conwayWalletNotDelegatedToDRep')
    .where('code', 'withdrawal_not_possible_without_vote')
    .result();
};
