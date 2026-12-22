import { observable } from 'mobx';
import BigNumber from 'bignumber.js';
import type {
  TransactionAddresses,
  TransactionType,
  TransactionState,
} from '../api/transactions/types';
import type { Tokens } from '../api/assets/types';
import type { TransactionMetadata } from '../types/TransactionMetadata';

// @ts-ignore ts-migrate(2304) FIXME: Cannot find name 'EnumMap'.
export const TransactionStates: EnumMap<string, TransactionState> = {
  PENDING: 'pending',
  OK: 'in_ledger',
  EXPIRED: 'expired',
  FAILED: 'failed',
  SUBMISSION_UNKNOWN: 'submission-unknown',
};
// @ts-ignore ts-migrate(2304) FIXME: Cannot find name 'EnumMap'.
export const TransactionTypes: EnumMap<string, TransactionType> = {
  CARD: 'card',
  EXPEND: 'expend',
  INCOME: 'income',
  EXCHANGE: 'exchange',
  VOTE: 'vote',
};
export const TransactionWithdrawal = 'self' as const;
// A direct deposit into a stake address. It is no part of the transaction's
// amount. A sub-transaction's deposit is listed both in its own history entry
// and in that of the transaction carrying it, so it must not be summed across
// entries.
export type DirectDeposit = {
  stakeAddress: string;
  amount: BigNumber;
  // Whether the stake address is one of the wallet's.
  ours: boolean;
  // Unset when the transaction's own body declares the deposit.
  subTransactionId?: string;
};
export class WalletTransaction {
  @observable
  id = '';
  @observable
  type: TransactionType;
  @observable
  title = '';
  @observable
  amount: BigNumber;
  @observable
  fee: BigNumber;
  @observable
  deposit: BigNumber;
  @observable
  assets: Tokens;
  @observable
  date: Date | null | undefined;
  @observable
  description = '';
  @observable
  addresses: TransactionAddresses = {
    from: [],
    to: [],
    withdrawals: [],
  };
  @observable
  directDeposits?: Array<DirectDeposit>;
  @observable
  state: TransactionState;
  @observable
  confirmations: number;
  @observable
  slotNumber: number | null | undefined;
  @observable
  epochNumber: number | null | undefined;
  @observable
  metadata: TransactionMetadata | null | undefined;
  @observable
  transferAmount?: BigNumber;
  @observable
  isSelfTransfer?: boolean;
  @observable
  amountIsKnown?: boolean;
  @observable
  hasCertificates?: boolean;
  @observable
  localSubmission?: boolean;
  // The height of the block that holds the transaction, from the wallet. Set
  // only in a Dojo build, whose transaction stopwatch names the block.
  @observable
  blockHeight?: number;
  // Raw backend evidence used before wallet ownership is applied in the store.
  hasOnlyAda?: boolean;

  constructor(data: {
    id: string;
    type: TransactionType;
    title: string;
    amount: BigNumber;
    fee: BigNumber;
    deposit: BigNumber;
    date: Date | null | undefined;
    assets: Tokens;
    description: string;
    addresses: TransactionAddresses;
    directDeposits?: Array<DirectDeposit>;
    state: TransactionState;
    confirmations: number;
    slotNumber: number | null | undefined;
    epochNumber: number | null | undefined;
    metadata: TransactionMetadata | null | undefined;
    transferAmount?: BigNumber;
    isSelfTransfer?: boolean;
    amountIsKnown?: boolean;
    hasCertificates?: boolean;
    localSubmission?: boolean;
    blockHeight?: number;
    hasOnlyAda?: boolean;
  }) {
    Object.assign(this, data);
  }
}
