import BigNumber from 'bignumber.js';
import {
  DirectDeposit,
  TransactionStates,
  TransactionTypes,
  WalletTransaction,
} from '../domains/WalletTransaction';
import { getReceivedDirectDeposit } from './directDeposits';
import {
  generateFilterOptions,
  isTransactionInFilterRange,
} from './transaction';

const id = 'ab'.repeat(32);
const deposit = (overrides: Partial<DirectDeposit> = {}): DirectDeposit => ({
  stakeAddress: 'stake_own',
  amount: new BigNumber(10),
  ours: true,
  ...overrides,
});
const entry = (
  directDeposits?: Array<DirectDeposit>,
  amount = new BigNumber(0),
  type = TransactionTypes.INCOME
) =>
  new WalletTransaction({
    id,
    type,
    title: '',
    amount,
    fee: new BigNumber(0),
    deposit: new BigNumber(0),
    date: new Date('2026-12-22T12:00:00.000Z'),
    assets: [],
    description: '',
    addresses: { from: [], to: [], withdrawals: [] },
    directDeposits,
    state: TransactionStates.OK,
    confirmations: 1,
    slotNumber: 1,
    epochNumber: 1,
    metadata: null,
  });

describe('getReceivedDirectDeposit', () => {
  it('sums the own body’s deposits into the wallet’s addresses', () => {
    const tx = entry([
      deposit(),
      deposit({ subTransactionId: id, amount: new BigNumber(2) }),
      deposit({ subTransactionId: 'other', amount: new BigNumber(100) }),
      deposit({ ours: false, amount: new BigNumber(1000) }),
    ]);
    expect(getReceivedDirectDeposit(tx).toString()).toBe('12');
    expect(tx.amount.toString()).toBe('0');
  });

  it.each([
    ['the field is missing', entry(undefined)],
    ['there is no deposit', entry([])],
    ['the deposit is someone else’s', entry([deposit({ ours: false })])],
    [
      'only a carried sub-transaction deposits',
      entry([deposit({ subTransactionId: 'other' })]),
    ],
    ['ada also arrives', entry([deposit()], new BigNumber(3))],
    [
      'the wallet paid',
      entry([deposit()], new BigNumber(-10), TransactionTypes.EXPEND),
    ],
  ])('is null when %s', (_case, tx) => {
    expect(getReceivedDirectDeposit(tx)).toBeNull();
  });

  it('is null when tokens also reach the wallet', () => {
    const tx = entry([deposit()]);
    tx.assets = [
      {
        policyId: 'policy',
        assetName: '41',
        uniqueId: 'policy41',
        quantity: new BigNumber(1),
        address: 'addr_own',
      },
    ];
    expect(
      getReceivedDirectDeposit(tx, (address) => address === 'addr_own')
    ).toBeNull();
    expect(getReceivedDirectDeposit(tx, () => false).toString()).toBe('10');
  });
});

describe('transaction filters and a received direct deposit', () => {
  const received = entry([deposit()]);

  it('match it on the deposited amount and as received', () => {
    expect(
      isTransactionInFilterRange({ fromAmount: '5' } as any, received)
    ).toBe(true);
    expect(isTransactionInFilterRange({ toAmount: '5' } as any, received)).toBe(
      false
    );
    expect(
      isTransactionInFilterRange({ outgoingChecked: false } as any, received)
    ).toBe(true);
    expect(
      isTransactionInFilterRange({ incomingChecked: false } as any, received)
    ).toBe(false);
  });

  it('default to an amount range that includes it', () => {
    const options = generateFilterOptions([
      received,
      entry(undefined, new BigNumber(3)),
    ]);
    expect([options.fromAmount, options.toAmount]).toEqual(['3', '10']);
  });
});
