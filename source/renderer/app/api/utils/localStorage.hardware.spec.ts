import { get, set, unset } from 'lodash';
import LocalStorageApi from './localStorage';
import { STORAGE_KEYS as keys } from '../../../../common/config/electron-store.config';

describe('LocalStorageApi hardware metadata', () => {
  let saved: Record<string, any>;
  beforeEach(() => {
    saved = {
      [keys.HARDWARE_WALLETS]: {
        wallet: {
          id: 'wallet',
          disconnected: true,
          device: {
            deviceType: 'trezor',
            deviceModel: 'T',
            path: 'live',
            disconnected: false,
          },
          extendedPublicKey: {
            publicKeyHex: '11'.repeat(32),
            chainCodeHex: '22'.repeat(32),
          },
        },
        other: {
          id: 'other',
          disconnected: false,
          device: { path: 'other-path' },
        },
      },
      [keys.HARDWARE_WALLET_DEVICES]: {
        device: {
          id: 'device',
          paired: 'wallet',
          disconnected: true,
          path: 'live',
        },
      },
    };
    jest
      .spyOn(LocalStorageApi, 'get')
      .mockImplementation(async (key, fallback, id) =>
        JSON.parse(
          JSON.stringify(
            get(saved[key], id || '', id ? fallback : saved[key]) ?? fallback
          )
        )
      );
    jest
      .spyOn(LocalStorageApi, 'set')
      .mockImplementation(async (key, data, id) => {
        if (id) set(saved[key], id, data);
        else saved[key] = data;
      });
    jest.spyOn(LocalStorageApi, 'unset').mockImplementation(async (key, id) => {
      unset(saved[key], id!);
    });
  });
  afterEach(() => jest.restoreAllMocks());

  it('preserves malformed records without preventing valid pairings from loading', async () => {
    Object.assign(saved[keys.HARDWARE_WALLETS], {
      missing: null,
      primitive: false,
      empty: {},
      incomplete: { id: 'incomplete' },
    });
    const records = await new LocalStorageApi().getHardwareWalletsLocalData();
    expect(records).toMatchObject({
      missing: null,
      primitive: false,
      empty: {},
      incomplete: { id: 'incomplete' },
    });
    expect(records.wallet.device).not.toHaveProperty('disconnected');
  });

  it('migrates existing true/false flags with field deletes while preserving pairing and concurrent metadata', async () => {
    const storage = new LocalStorageApi();
    const originalKey = {
      ...saved[keys.HARDWARE_WALLETS].wallet.extendedPublicKey,
    };
    (LocalStorageApi.unset as jest.Mock).mockImplementation(async (key, id) => {
      saved[keys.HARDWARE_WALLETS].wallet.concurrentField = 'keep';
      unset(saved[key], id);
    });
    const records = await storage.getHardwareWalletsLocalData();
    expect(records.wallet).not.toHaveProperty('disconnected');
    expect(records.wallet.device).not.toHaveProperty('disconnected');
    expect(records.other).not.toHaveProperty('disconnected');
    expect(saved[keys.HARDWARE_WALLETS].wallet).toMatchObject({
      concurrentField: 'keep',
      extendedPublicKey: originalKey,
      device: { path: 'live' },
    });
    expect(LocalStorageApi.set).not.toHaveBeenCalled();
    expect(LocalStorageApi.unset).toHaveBeenCalledWith(
      keys.HARDWARE_WALLETS,
      'wallet.disconnected'
    );
    const count = (LocalStorageApi.unset as jest.Mock).mock.calls.length;
    await storage.getHardwareWalletsLocalData();
    expect(LocalStorageApi.unset).toHaveBeenCalledTimes(count);
  });

  it('migrates recognized devices without removing their identity or pairing', async () => {
    const records = await new LocalStorageApi().getHardwareWalletDevices();
    expect(records.device).toEqual({
      id: 'device',
      paired: 'wallet',
      path: 'live',
    });
    expect(saved[keys.HARDWARE_WALLET_DEVICES].device).not.toHaveProperty(
      'disconnected'
    );
  });

  it('strips obsolete flags from all single-record write paths and retains other records', async () => {
    const storage = new LocalStorageApi();
    await storage.setHardwareWalletLocalData('wallet', {
      disconnected: false,
      device: {
        deviceType: 'trezor',
        deviceModel: 'T',
        path: 'new',
        disconnected: true,
      },
    });
    await storage.setHardwareWalletDevice('device', {
      disconnected: false,
      paired: 'wallet',
    });
    expect(saved[keys.HARDWARE_WALLETS].wallet).not.toHaveProperty(
      'disconnected'
    );
    expect(saved[keys.HARDWARE_WALLETS].wallet.device).not.toHaveProperty(
      'disconnected'
    );
    expect(
      saved[keys.HARDWARE_WALLETS].wallet.extendedPublicKey.publicKeyHex
    ).toBe('11'.repeat(32));
    expect(saved[keys.HARDWARE_WALLETS].other.id).toBe('other');
    expect(saved[keys.HARDWARE_WALLET_DEVICES].device).toEqual({
      id: 'device',
      paired: 'wallet',
      path: 'live',
    });
  });

  it('strips flags from bulk device writes', async () => {
    await new LocalStorageApi().overrideHardwareWalletDevices({
      device: { deviceType: 'ledger', disconnected: true, path: 'ledger' },
    } as any);
    expect(saved[keys.HARDWARE_WALLET_DEVICES]).toEqual({
      device: { deviceType: 'ledger', path: 'ledger' },
    });
  });
});
