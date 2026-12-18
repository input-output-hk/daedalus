import HardwareWalletsStore from './HardwareWalletsStore';
import { getHardwareWalletTransportChannel } from '../ipc/getHardwareWalletChannel';
import { HwDeviceStatuses } from '../domains/Wallet';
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

const setup = () => {
  const trezor = {
    deviceType: 'trezor',
    deviceModel: 'T',
    deviceId: 'trezor-id',
    path: 'remembered-path',
    paired: null,
  };
  const ledger = { deviceType: 'ledger', path: 'ledger-path', paired: null };
  const store = new HardwareWalletsStore(
    {
      ada: {},
      localStorage: {
        getHardwareWalletsLocalData: jest.fn(async () => ({})),
        getHardwareWalletDevices: jest.fn(async () => ({ trezor, ledger })),
      },
    } as unknown as Api,
    {} as ActionsMap,
    {} as AnalyticsTracker
  );
  const probe = jest.spyOn(getHardwareWalletTransportChannel, 'request');
  probe.mockResolvedValue({ ...trezor, firmwareVersion: '2.9.4' } as any);
  store._refreshHardwareWalletsLocalData = jest.fn(async () => undefined);
  store._refreshHardwareWalletDevices = jest.fn(async () => undefined);
  return { store, probe };
};

describe('Trezor native USB renderer state', () => {
  afterEach(() => jest.restoreAllMocks());

  it('probes remembered Trezors without a Bridge installation or connection event', async () => {
    const { store, probe } = setup();
    await store.getAvailableDevices({ isTrezor: true });
    expect(probe).toHaveBeenCalledTimes(1);
    expect(probe).toHaveBeenCalledWith({
      devicePath: 'remembered-path',
      isTrezor: true,
    });
  });

  it('keeps transport-only failures out of the live device map', async () => {
    const { store } = setup();
    const device = {
      deviceType: 'ledger',
      path: 'ledger-path',
      disconnected: false,
    };
    store.connectedHardwareWalletsDevices.set('ledger-path', device as any);
    await store._changeHardwareWalletConnectionStatus({
      deviceType: 'trezor',
      error: { payload: { error: 'LIBUSB_ERROR_ACCESS' } },
    } as any);
    expect(store.hwDeviceStatus).toBe(
      HwDeviceStatuses.TREZOR_TRANSPORT_FAILURE
    );
    expect(Array.from(store.connectedHardwareWalletsDevices.keys())).toEqual([
      'ledger-path',
    ]);
    expect(store.connectedHardwareWalletsDevices.get('ledger-path')).toEqual(
      device
    );
    expect(store._refreshHardwareWalletDevices).not.toHaveBeenCalled();
  });

  it('reports missing USB transport without a Bridge installation prompt', async () => {
    const { store, probe } = setup();
    store.getLastUnpairedDevice = jest.fn(
      () => ({ deviceType: 'trezor', path: 'remembered-path' }) as any
    );
    store.stores = { wallets: {} } as any;
    store.hardwareWalletDevicesRequest.result = {};
    store.hardwareWalletsLocalDataRequest.result = {};
    probe.mockRejectedValueOnce({ code: 'Transport_Missing' });
    await expect(store.establishHardwareWalletConnection()).rejects.toThrow(
      'Trezor USB connection unavailable'
    );
    expect(store.hwDeviceStatus).toBe(
      HwDeviceStatuses.TREZOR_TRANSPORT_FAILURE
    );
  });
});
