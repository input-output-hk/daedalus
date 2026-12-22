import { _conditionToTxState, _createTransactionFromServerData } from './api';
import type { Transaction } from './transactions/types';
import { WalletUnits } from '../domains/Wallet';

jest.mock('./utils/request', () => ({ request: jest.fn() }));

const transaction = (overrides: Partial<Transaction> = {}): Transaction => ({
  id: 'ab'.repeat(32),
  amount: { quantity: 1000000, unit: WalletUnits.LOVELACE },
  fee: { quantity: 200000, unit: WalletUnits.LOVELACE },
  deposit_taken: { quantity: 0, unit: WalletUnits.LOVELACE },
  deposit_returned: { quantity: 0, unit: WalletUnits.LOVELACE },
  inserted_at: {
    time: new Date('2026-01-01T00:00:00.000Z'),
    block: { slot_number: 1, epoch_number: 2 },
  },
  depth: { quantity: 3, unit: 'block' },
  direction: 'outgoing',
  inputs: [
    {
      id: 'cd'.repeat(32),
      index: 0,
      address: 'addr_test1',
      amount: { quantity: 1200000, unit: WalletUnits.LOVELACE },
    },
  ],
  outputs: [
    {
      address: 'addr_test1',
      amount: { quantity: 1000000, unit: WalletUnits.LOVELACE },
    },
  ],
  withdrawals: [],
  status: 'in_ledger',
  ...overrides,
});

describe('transaction history conversion', () => {
  const originalCapability = global.cip30Enabled;
  beforeEach(() => {
    global.cip30Enabled = true;
  });
  afterEach(() => {
    global.cip30Enabled = originalCapability;
  });

  it('preserves upstream pending, confirmed and expired amounts and assets', () => {
    global.cip30Enabled = false;
    expect(_conditionToTxState('pending')).toBe('pending');
    expect(_conditionToTxState('in_ledger')).toBe('in_ledger');
    expect(_conditionToTxState('expired')).toBe('expired');
    expect(_conditionToTxState('unexpected')).toBe('in_ledger');
    const converted = _createTransactionFromServerData(
      transaction({
        status: 'expired',
        outputs: [
          {
            address: 'target-address',
            amount: { quantity: 1000000, unit: WalletUnits.LOVELACE },
            assets: [
              { policy_id: 'cd'.repeat(28), asset_name: '41', quantity: 7 },
            ],
          },
        ],
      })
    );
    expect(converted.state).toBe('expired');
    expect(converted.amount.toString()).toBe('-1');
    expect(converted.fee.toString()).toBe('0.2');
    expect(converted.assets[0]).toMatchObject({
      policyId: 'cd'.repeat(28),
      assetName: '41',
      address: 'target-address',
    });
    expect(converted.assets[0].quantity.toString()).toBe('7');
  });

  it('keeps backend states honest and carries certificate/pure-ADA evidence', () => {
    expect(_conditionToTxState('expired')).toBe('expired');
    expect(_conditionToTxState('failed')).toBe('failed');
    expect(_conditionToTxState('unexpected')).toBe('submission-unknown');

    const plain = _createTransactionFromServerData(transaction());
    expect(plain).toMatchObject({
      amountIsKnown: true,
      hasCertificates: false,
      hasOnlyAda: true,
    });

    const unresolvedShape = _createTransactionFromServerData(
      transaction({ inputs: [] })
    );
    expect(unresolvedShape.hasOnlyAda).toBe(false);

    const certified = _createTransactionFromServerData(
      transaction({
        certificates: [
          {
            certificate_type: 'cast_vote',
            reward_account_path: [],
          },
        ],
      })
    );
    expect(certified.hasCertificates).toBe(true);
    expect(certified.type).toBe('vote');
  });

  describe('direct deposits', () => {
    const lovelace = (quantity: number) => ({
      quantity,
      unit: WalletUnits.LOVELACE as const,
    });
    const subTransaction = 'ef'.repeat(32);
    const convert = (overrides: Partial<Transaction> = {}) =>
      _createTransactionFromServerData(transaction(overrides));

    it('reads a missing field and an empty list as none', () => {
      expect(convert().directDeposits).toEqual([]);
      expect(convert({ direct_deposits: [] }).directDeposits).toEqual([]);
    });

    it('keeps own and other addresses and the declaring sub-transaction', () => {
      const [own, other] = convert({
        direct_deposits: [
          {
            stake_address: 'stake_own',
            amount: lovelace(2500000),
            ours: true,
            level: 'top',
          },
          {
            stake_address: 'stake_other',
            amount: lovelace(0),
            ours: false,
            level: { sub_transaction: subTransaction },
          },
        ],
      }).directDeposits;
      expect(own).toEqual({
        stakeAddress: 'stake_own',
        amount: expect.anything(),
        ours: true,
      });
      expect(own.amount.toString()).toBe('2.5');
      expect(other).toEqual({
        stakeAddress: 'stake_other',
        amount: expect.anything(),
        ours: false,
        subTransactionId: subTransaction,
      });
      expect(other.amount.toString()).toBe('0');
    });

    it('lists none for a transaction that failed script validation', () => {
      const declared = [
        {
          stake_address: 'stake_own',
          amount: lovelace(9000000),
          ours: true,
          level: 'top' as const,
        },
      ];
      expect(
        convert({ direct_deposits: declared, script_validity: 'invalid' })
          .directDeposits
      ).toEqual([]);
      expect(
        convert({ direct_deposits: declared, script_validity: 'valid' })
          .directDeposits
      ).toHaveLength(1);
    });

    it('leaves amount, fee and deposit as the wallet reports them', () => {
      // The same sub-transaction deposit, listed by both history entries.
      const deposit = {
        stake_address: 'stake_own',
        amount: lovelace(9000000),
        ours: true,
        level: { sub_transaction: subTransaction },
      };
      const carrier = convert({ direct_deposits: [deposit] });
      const subEntry = convert({
        id: subTransaction,
        direct_deposits: [deposit],
      });
      [carrier, subEntry].forEach((converted) => {
        expect(converted.amount.toString()).toBe('-1');
        expect(converted.fee.toString()).toBe('0.2');
        expect(converted.deposit.toString()).toBe('0');
        expect(converted.directDeposits).toHaveLength(1);
        expect(converted.directDeposits[0].amount.toString()).toBe('9');
      });
    });
  });

  describe('block height', () => {
    const originalIsDojo = global.isDojo;
    afterEach(() => {
      global.isDojo = originalIsDojo;
    });
    // The wallet writes the block reference flat: slots, time and height side
    // by side.
    const inLedger = () =>
      transaction({
        inserted_at: {
          time: new Date('2026-12-20T13:20:42Z'),
          block: { slot_number: 4842, epoch_number: 10 },
          height: { quantity: 10296, unit: 'block' },
        },
      });

    it('reads the height of the block from inserted_at in a Dojo build', () => {
      global.isDojo = true;
      expect(_createTransactionFromServerData(inLedger()).blockHeight).toBe(
        10296
      );
    });

    it('gives no height for a pending transaction', () => {
      global.isDojo = true;
      expect(
        _createTransactionFromServerData(
          transaction({ status: 'pending', inserted_at: undefined })
        ).blockHeight
      ).toBeUndefined();
    });

    it('leaves the height out of every other build', () => {
      global.isDojo = false;
      expect(
        _createTransactionFromServerData(inLedger()).blockHeight
      ).toBeUndefined();
    });
  });
});
