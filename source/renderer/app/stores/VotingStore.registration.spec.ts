import VotingStore from './VotingStore';
import type { Api } from '../api';
import { noopAnalyticsTracker } from '../analytics';

const buildStore = (cip30Enabled: boolean) => {
  global.cip30Enabled = cip30Enabled;
  let locked = false;
  const lockedDuringSubmit: Array<boolean> = [];
  const createVotingRegistrationTransaction = jest.fn(async () => {
    lockedDuringSubmit.push(locked);
    return { id: 'registration' };
  });
  const createWalletSignature = jest.fn(async () => Buffer.from('abcd', 'hex'));
  const store = new VotingStore(
    {
      ada: { createVotingRegistrationTransaction, createWalletSignature },
    } as unknown as Api,
    {} as never,
    noopAnalyticsTracker
  );
  const withWalletSendLock = jest.fn(
    async (_walletId: string, work: () => Promise<unknown>) => {
      locked = true;
      try {
        return await work();
      } finally {
        locked = false;
      }
    }
  );
  store.configure({
    transactions: { withWalletSendLock },
    addresses: {
      getAddressesByWalletId: async () => [{ id: 'addr_test1' }],
      getAutomaticReceivingAddress: async () => ({ id: 'addr_test1' }),
    },
    wallets: { getWalletById: () => ({ isHardwareWallet: false }) },
    networkStatus: { absoluteSlotNumber: 100 },
  } as unknown as Parameters<VotingStore['configure']>[0]);
  store.selectedWalletId = 'wallet';
  store.prepareVotingData = jest.fn(async () => ({
    addressHex: 'aa',
    votingKey: 'bb',
    stakeKey: 'cc',
    role: 'mutable_account',
    index: '0',
  })) as unknown as VotingStore['prepareVotingData'];
  store._startTransactionPolling = jest.fn();
  store._nextRegistrationStep = jest.fn();
  return {
    store,
    withWalletSendLock,
    lockedDuringSubmit,
    createVotingRegistrationTransaction,
  };
};

describe('VotingStore registration transaction', () => {
  const originalCapability = global.cip30Enabled;
  afterEach(() => {
    global.cip30Enabled = originalCapability;
  });

  it('sends the registration while holding the wallet send lock', async () => {
    const fixture = buildStore(false);
    await fixture.store._sendTransaction({
      amount: 1000000,
      passphrase: 'password',
    });
    expect(fixture.withWalletSendLock).toHaveBeenCalledWith(
      'wallet',
      expect.any(Function)
    );
    expect(fixture.createVotingRegistrationTransaction).toHaveBeenCalledTimes(
      1
    );
    expect(fixture.lockedDuringSubmit).toEqual([true]);
    expect(fixture.store.transactionId).toBe('registration');
  });

  it.each([false, true])(
    'sends one registration when the form is submitted again while it runs (CIP-30 %s)',
    async (cip30Enabled) => {
      const fixture = buildStore(cip30Enabled);
      const registration = { amount: 1000000, passphrase: 'password' };
      await Promise.all([
        fixture.store._sendTransaction(registration),
        fixture.store._sendTransaction(registration),
        new Promise((resolve) => setTimeout(resolve, 2)).then(() =>
          fixture.store._sendTransaction(registration)
        ),
      ]);
      // One key made, one transaction sent with it, one step taken.
      expect(fixture.store.prepareVotingData).toHaveBeenCalledTimes(1);
      expect(fixture.createVotingRegistrationTransaction).toHaveBeenCalledTimes(
        1
      );
      expect(fixture.store._nextRegistrationStep).toHaveBeenCalledTimes(1);

      await fixture.store._sendTransaction(registration);
      expect(fixture.createVotingRegistrationTransaction).toHaveBeenCalledTimes(
        2
      );
    }
  );

  it('keeps the CIP-30 build outside the store-level lock', async () => {
    const fixture = buildStore(true);
    await fixture.store._sendTransaction({
      amount: 1000000,
      passphrase: 'password',
    });
    expect(fixture.withWalletSendLock).not.toHaveBeenCalled();
    expect(fixture.createVotingRegistrationTransaction).toHaveBeenCalledTimes(
      1
    );
  });
});
