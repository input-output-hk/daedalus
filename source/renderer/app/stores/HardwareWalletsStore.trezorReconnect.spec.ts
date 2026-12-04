import { autorun } from 'mobx';
import HardwareWalletsStore from './HardwareWalletsStore';
import {
  getHardwareWalletTransportChannel,
  signExactHardwareTransactionChannel,
} from '../ipc/getHardwareWalletChannel';
import type { Api } from '../api';
import type { ActionsMap } from '../actions';
import type { AnalyticsTracker } from '../analytics';

jest.mock('@trezor/connect', () => ({}));
jest.mock('../utils/logging', () => ({
  logger: {
    debug: jest.fn(),
    error: jest.fn(),
    info: jest.fn(),
    warn: jest.fn(),
  },
}));

const setup = (savedPath: string | null = null) => {
  const key = { publicKeyHex: '11'.repeat(32), chainCodeHex: '22'.repeat(32) };
  const stored = {
    wallet: {
      id: 'wallet',
      disconnected: true,
      extendedPublicKey: key,
      device: {
        deviceType: 'trezor',
        deviceModel: 'T',
        deviceId: null as string | null,
        path: savedPath,
      },
    },
  };
  const persist = jest.fn(async (walletId, data) => {
    Object.assign(stored[walletId], data);
    return stored;
  });
  const store = new HardwareWalletsStore(
    {
      ada: {},
      localStorage: {
        getHardwareWalletsLocalData: jest.fn(async () =>
          JSON.parse(JSON.stringify(stored))
        ),
        setHardwareWalletLocalData: persist,
        getHardwareWalletDevices: jest.fn(async () => ({})),
        setHardwareWalletDevice: jest.fn(async () => ({})),
      },
    } as unknown as Api,
    {} as ActionsMap,
    {} as AnalyticsTracker
  );
  store.hardwareWalletsLocalDataRequest.result = stored as any;
  store.stores = { wallets: { refreshWalletsData: jest.fn() } } as any;
  store.connectedHardwareWalletsDevices.set('live-path', {
    deviceType: 'trezor',
    deviceId: 'trezor-id',
    deviceModel: 'T',
    path: 'live-path',
    disconnected: false,
  } as any);
  const features = {
    deviceType: 'trezor' as const,
    deviceModel: 'T',
    deviceId: 'trezor-id',
    deviceName: 'Model T',
    path: 'live-path',
    firmwareVersion: '2.9.4',
  };
  const probe = jest
    .spyOn(getHardwareWalletTransportChannel, 'request')
    .mockResolvedValue(features);
  const sign = jest
    .spyOn(signExactHardwareTransactionChannel, 'request')
    .mockResolvedValue({
      witnessSetCbor: 'a0',
      signedTransactionCbor: '84a0a0f5f6',
    });
  const exportKey = jest.spyOn(store, '_requestExtendedPublicKey');
  const preparation = {
    status: 'ready',
    exact: {
      capability: (store as any).getNativeTransactionCapability('wallet'),
    },
  };
  const send = () => (store as any).signExactTransaction('wallet', preparation);
  return {
    store,
    stored,
    key,
    features,
    probe,
    sign,
    persist,
    exportKey,
    send,
  };
};

describe('HardwareWalletsStore native Trezor signing', () => {
  it.each([null, {}, { id: 'wallet' }, { device: {} }])(
    'treats incomplete pairing %j as disconnected',
    (pairing) => {
      const { store } = setup();
      store.hardwareWalletsLocalDataRequest.result = { wallet: pairing } as any;
      expect(store.isHardwareWalletConnected('wallet')).toBe(false);
      expect(
        store.getConnectedHardwareWalletDevice(undefined as any)
      ).toBeUndefined();
    }
  );

  it('corrects a mistaken stored model from the live Trezor before signing', async () => {
    const { store, key, sign, send } = setup('live-path');
    store.hardwareWalletsConnectionData.wallet.device.deviceModel = '1';
    expect(store.isHardwareWalletConnected('wallet')).toBe(true);
    await send();
    expect(store.hardwareWalletsConnectionData.wallet).toMatchObject({
      extendedPublicKey: key,
      device: { deviceModel: 'T' },
    });
    expect(sign).toHaveBeenCalledTimes(1);
  });
  const originalCip30Enabled = global.cip30Enabled;
  beforeEach(() => {
    global.cip30Enabled = true;
  });
  afterEach(() => {
    global.cip30Enabled = originalCip30Enabled;
    jest.restoreAllMocks();
  });

  it.each([null, 'old-path', 'live-path'])(
    'accepts a replacement Trezor with a new ID and saved path %s',
    async (savedPath) => {
      const { store, key, sign, send } = setup(savedPath);
      store.hardwareWalletsConnectionData.wallet.device.deviceId =
        'old-device-id';
      expect(store.isHardwareWalletConnected('wallet')).toBe(true);
      await send();
      expect(sign).toHaveBeenCalledTimes(1);
      expect(store.hardwareWalletsConnectionData.wallet).toMatchObject({
        extendedPublicKey: key,
        device: { deviceId: 'trezor-id', path: 'live-path' },
      });
    }
  );

  it('prefers the saved ID over a stale path when several Trezors are connected', async () => {
    const { store, features, probe, send } = setup('other-path');
    store.hardwareWalletsConnectionData.wallet.device.deviceId = 'trezor-id';
    store.connectedHardwareWalletsDevices.set('other-path', {
      ...features,
      path: 'other-path',
      deviceId: 'other-id',
      disconnected: false,
      eventType: 'device-connect',
    });
    expect(
      store.getConnectedHardwareWalletDevice(
        store.hardwareWalletsConnectionData.wallet.device
      )?.path
    ).toBe('live-path');
    await send();
    expect(probe).toHaveBeenCalledWith({
      devicePath: 'live-path',
      isTrezor: true,
    });
  });

  it('rejects several replacement Trezors when neither identity nor path selects one', async () => {
    const { store, features, probe, sign, persist, send } = setup('old-path');
    store.hardwareWalletsConnectionData.wallet.device.deviceId = 'old-id';
    store.connectedHardwareWalletsDevices.set('other-path', {
      ...features,
      path: 'other-path',
      deviceId: 'other-id',
      disconnected: false,
      eventType: 'device-connect',
    });
    expect(store.isHardwareWalletConnected('wallet')).toBe(false);
    await expect(send()).rejects.toThrow('Hardware wallet is not connected');
    expect(probe).not.toHaveBeenCalled();
    expect(sign).not.toHaveBeenCalled();
    expect(persist).not.toHaveBeenCalled();
  });

  it('can retry with the correct Trezor after a wrong device signature is rejected', async () => {
    const { store, key, features, probe, sign, send } = setup();
    sign.mockRejectedValueOnce(new Error('Invalid hardware signature'));
    await expect(send()).rejects.toThrow('Invalid hardware signature');
    expect(store.hardwareWalletsConnectionData.wallet.device.deviceId).toBe(
      'trezor-id'
    );
    await store._changeHardwareWalletConnectionStatus({
      ...features,
      disconnected: true,
      eventType: 'device-disconnect',
    } as any);
    const correctDevice = {
      ...features,
      deviceId: 'right-id',
      path: 'right-path',
    };
    await store._changeHardwareWalletConnectionStatus({
      ...correctDevice,
      disconnected: false,
      eventType: 'device-connect',
    } as any);
    probe.mockResolvedValue(correctDevice);
    expect(store.isHardwareWalletConnected('wallet')).toBe(true);
    await send();
    expect(sign).toHaveBeenCalledTimes(2);
    expect(store.hardwareWalletsConnectionData.wallet).toMatchObject({
      extendedPublicKey: key,
      device: { deviceId: 'right-id', path: 'right-path' },
    });
  });

  it('ignores malformed pairings during Trezor events and wallet lookups', async () => {
    const { store, features, send, sign } = setup();
    store.hardwareWalletsLocalDataRequest.result = {
      nullRecord: null,
      incomplete: { id: 'incomplete' },
      wallet: store.hardwareWalletsConnectionData.wallet,
    } as any;
    await expect(
      store._changeHardwareWalletConnectionStatus({
        ...features,
        disconnected: false,
        eventType: 'device-connect',
      } as any)
    ).resolves.toBeUndefined();
    // Events reload serialized metadata; retain the malformed records for the lookups.
    store.hardwareWalletsLocalDataRequest.result = {
      nullRecord: null,
      incomplete: { id: 'incomplete' },
      wallet: store.hardwareWalletsConnectionData.wallet,
    } as any;
    expect(store.getDappTransactionCapability('wallet').vendor).toBe('trezor');
    expect(store.checkIsTrezorByWalletId('wallet')).toBe(true);
    expect(store.checkIsTrezorByWalletId('incomplete')).toBe(false);
    expect(() => store.getDappTransactionCapability('incomplete')).toThrow(
      'Hardware wallet is not paired'
    );
    expect(store.getDappConnectorCapability('incomplete')).toBeUndefined();
    expect(store._getHardwareWalletDeviceInfoByWalletId('wallet')?.id).toBe(
      'wallet'
    );
    await send();
    expect(sign).toHaveBeenCalledTimes(1);
  });

  it.each([null, 'old-path', 'live-path'])(
    'refreshes saved path %s before signing without exporting the account key',
    async (savedPath) => {
      const { store, key, probe, sign, exportKey, send } = setup(savedPath);
      await send();
      expect(probe).toHaveBeenCalledWith({
        devicePath: 'live-path',
        isTrezor: true,
      });
      expect(store.hardwareWalletsConnectionData.wallet).toMatchObject({
        extendedPublicKey: key,
        device: {
          path: 'live-path',
          deviceId: 'trezor-id',
          firmwareVersion: '2.9.4',
        },
      });
      expect(sign).toHaveBeenCalledTimes(1);
      expect(sign).toHaveBeenCalledWith(
        expect.objectContaining({ vendor: 'trezor', walletId: 'wallet' })
      );
      expect(exportKey).not.toHaveBeenCalled();
    }
  );

  it.each(['missing', 'ambiguous'])(
    'refuses a %s live connection',
    async (scenario) => {
      const { store, probe, sign, persist, send } = setup();
      if (scenario === 'missing') store.connectedHardwareWalletsDevices.clear();
      else
        store.connectedHardwareWalletsDevices.set(
          scenario === 'ambiguous' ? 'other-path' : 'live-path',
          {
            deviceType: 'trezor',
            deviceModel: 'T',
            path: scenario === 'ambiguous' ? 'other-path' : 'live-path',
            disconnected: false,
          } as any
        );
      await expect(send()).rejects.toThrow('Hardware wallet is not connected');
      expect(probe).not.toHaveBeenCalled();
      expect(sign).not.toHaveBeenCalled();
      expect(persist).not.toHaveBeenCalled();
    }
  );

  it.each([true, false])(
    'accepts routine getFeatures events and reloaded pairing objects (event has device ID: %s)',
    async (hasDeviceId) => {
      const { store, features, probe, sign, persist, send } = setup();
      if (!hasDeviceId)
        store.connectedHardwareWalletsDevices.get('live-path')!.deviceId =
          undefined;
      probe.mockImplementation(async () => {
        await store._changeHardwareWalletConnectionStatus({
          ...features,
          deviceId: hasDeviceId ? features.deviceId : undefined,
          disconnected: false,
          eventType: 'device-changed',
        } as any);
        return features;
      });
      await send();
      await send();
      expect(sign).toHaveBeenCalledTimes(2);
      expect(persist).toHaveBeenCalledTimes(2);
      expect(
        persist.mock.calls.every(([, data]) => !('disconnected' in data))
      ).toBe(true);
    }
  );

  it('reacts to live device changes despite a stale saved disconnected flag', () => {
    const { store } = setup('live-path');
    const states: Array<boolean> = [];
    const live = store.connectedHardwareWalletsDevices.get('live-path')!;
    const stop = autorun(() =>
      states.push(store.isHardwareWalletConnected('wallet'))
    );
    try {
      store.connectedHardwareWalletsDevices.delete('live-path');
      store.connectedHardwareWalletsDevices.set('live-path', live);
      expect(states).toEqual([true, false, true]);
    } finally {
      stop();
    }
  });

  it('refuses an absent device even if legacy metadata says connected', async () => {
    const { store, sign, send } = setup('live-path');
    (store.hardwareWalletsConnectionData.wallet as any).disconnected = false;
    store.connectedHardwareWalletsDevices.clear();
    expect(store.isHardwareWalletConnected('wallet')).toBe(false);
    await expect(send()).rejects.toThrow('Hardware wallet is not connected');
    expect(sign).not.toHaveBeenCalled();
  });

  it('selects remembered unpaired devices only from live transport state and returns the live path', () => {
    const { store } = setup();
    store.hardwareWalletDevicesRequest.result = {
      remembered: {
        deviceType: 'trezor',
        deviceModel: 'T',
        deviceId: 'trezor-id',
        path: 'old-path',
        paired: null,
        disconnected: true,
      },
      absent: {
        deviceType: 'ledger',
        deviceModel: 'europa',
        path: 'absent',
        paired: null,
        disconnected: false,
      },
    } as any;
    expect(store.getLastUnpairedDevice()).toMatchObject({
      id: 'remembered',
      path: 'live-path',
    });
    store.connectedHardwareWalletsDevices.clear();
    expect(store.getLastUnpairedDevice()).toBeUndefined();
  });

  it.each([
    'disconnected',
    'replaced',
    'unpaired',
    'changed-account',
    'wrong-features',
    'wrong-device-id',
  ])('refuses %s state after the features probe', async (scenario) => {
    const { store, features, probe, sign, persist, send } = setup();
    probe.mockImplementationOnce(async () => {
      if (scenario === 'disconnected')
        store.connectedHardwareWalletsDevices.get('live-path')!.disconnected =
          true;
      if (scenario === 'replaced')
        store.connectedHardwareWalletsDevices.set('live-path', {
          ...store.connectedHardwareWalletsDevices.get('live-path'),
          deviceId: 'different-trezor',
        } as any);
      if (scenario === 'unpaired')
        store.hardwareWalletsLocalDataRequest.result = {};
      if (scenario === 'changed-account')
        store.hardwareWalletsLocalDataRequest.result.wallet.extendedPublicKey.publicKeyHex =
          '33'.repeat(32);
      if (scenario === 'wrong-device-id')
        return { ...features, deviceId: 'different-trezor' };
      return scenario === 'wrong-features'
        ? { ...features, deviceModel: '1' }
        : features;
    });
    await expect(send()).rejects.toThrow('Hardware wallet connection changed');
    expect(sign).not.toHaveBeenCalled();
    expect(persist).not.toHaveBeenCalled();
  });

  it('refuses disconnect and reconnect of the same device during the probe', async () => {
    const { store, features, probe, sign, send } = setup();
    probe.mockImplementationOnce(async () => {
      await store._changeHardwareWalletConnectionStatus({
        ...features,
        disconnected: true,
        eventType: 'device-disconnect',
      } as any);
      await store._changeHardwareWalletConnectionStatus({
        ...features,
        disconnected: false,
        eventType: 'device-connect',
      } as any);
      return features;
    });
    await expect(send()).rejects.toThrow('Hardware wallet connection changed');
    expect(sign).not.toHaveBeenCalled();
  });

  it('propagates a failed features probe without signing or updating the pairing', async () => {
    const { probe, sign, persist, send } = setup();
    probe.mockRejectedValueOnce(new Error('Device is locked'));
    await expect(send()).rejects.toThrow('Device is locked');
    expect(sign).not.toHaveBeenCalled();
    expect(persist).not.toHaveBeenCalled();
  });

  it('refuses a device disconnected while refreshed metadata is being saved', async () => {
    const { store, stored, persist, sign, send } = setup();
    persist.mockImplementationOnce(async (walletId, data) => {
      Object.assign(stored[walletId], data);
      store.connectedHardwareWalletsDevices.clear();
      return stored;
    });
    await expect(send()).rejects.toThrow('Hardware wallet connection changed');
    expect(sign).not.toHaveBeenCalled();
  });
});
