import BigNumber from 'bignumber.js';
import {
  TransactionTypes,
  WalletTransaction,
} from '../domains/WalletTransaction';
import { filterAssets } from './assets';

// What a history entry that brought the wallet nothing but direct deposits
// received: the sum of its own body's deposits into the wallet's stake
// addresses, or null when the entry is anything else. It is for display and
// filtering, and leaves the entry's amount as the wallet reports it. A
// sub-transaction's deposit counts in that sub-transaction's entry only, so
// the entry of the transaction carrying it does not show it a second time.
export const getReceivedDirectDeposit = (
  { id, type, amount, assets, directDeposits }: WalletTransaction,
  isInternalAddress: (address: string) => boolean = () => false
): BigNumber | null => {
  // A zero amount is never outgoing: the wallet calls an entry outgoing only
  // when it spent more than it received.
  if (type === TransactionTypes.EXPEND || !amount?.isZero()) return null;
  const own = (directDeposits || []).filter(
    ({ ours, subTransactionId }) =>
      ours && (!subTransactionId || subTransactionId === id)
  );
  if (
    !own.length ||
    filterAssets(assets || [], TransactionTypes.INCOME, isInternalAddress)
      .length
  )
    return null;
  return own.reduce(
    (total, deposit) => total.plus(deposit.amount),
    new BigNumber(0)
  );
};
