import BigNumber from 'bignumber.js';
import {
  TransactionStates,
  TransactionTypes,
  WalletTransaction,
} from '../../../../domains/WalletTransaction';
import { TransactionInfo } from '../types';
import { VirtualTransactionList } from './VirtualTransactionList';

const transaction = (id: string): WalletTransaction =>
  new WalletTransaction({
    id,
    type: TransactionTypes.EXPEND,
    title: '',
    amount: new BigNumber('-1.17'),
    fee: new BigNumber('0.17'),
    deposit: new BigNumber(0),
    assets: [],
    date: new Date('2026-12-20T13:20:42Z'),
    description: '',
    addresses: {
      from: ['addr_test1sender'],
      to: ['addr_test1receiver'],
      withdrawals: [],
    },
    state: TransactionStates.OK,
    confirmations: 3,
    slotNumber: null,
    epochNumber: null,
    metadata: null,
    isSelfTransfer: false,
    amountIsKnown: true,
    hasCertificates: false,
  });

const row = (tx: WalletTransaction) =>
  new TransactionInfo({ tx, isFirstInGroup: true, isLastInGroup: false });

const listFor = (
  expanded: Array<WalletTransaction>,
  getExpandedRowExtraHeight?: (tx: WalletTransaction) => number
) =>
  new VirtualTransactionList({
    getExpandedTransactions: () =>
      new Map(expanded.map((tx) => [tx.id, tx] as [string, WalletTransaction])),
    renderRow: () => null,
    rows: [],
    getExpandedRowExtraHeight,
  });

describe('VirtualTransactionList', () => {
  it('adds the extra height it is given to an expanded row and to no collapsed one', () => {
    const sent = transaction('sent');
    const other = transaction('other');
    const plain = listFor([sent]);
    const withExtra = listFor([sent], () => 125);
    expect(withExtra.estimateRowHeight(row(sent))).toBe(
      plain.estimateRowHeight(row(sent)) + 125
    );
    expect(withExtra.estimateRowHeight(row(other))).toBe(
      plain.estimateRowHeight(row(other))
    );
  });

  it('estimates an expanded row from the base layout alone when given no extra height', () => {
    const sent = transaction('sent');
    // The base layout and the one-pixel bottom margin; jsdom lays out no
    // address or transaction id to measure.
    expect(listFor([sent]).estimateRowHeight(row(sent))).toBe(260 + 16 + 1);
  });
});
