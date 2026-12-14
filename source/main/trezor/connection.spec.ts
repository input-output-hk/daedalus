/** @jest-environment node */
import TrezorConnect from '@trezor/connect';
import { initTrezorConnect, reinitTrezorConnect } from './connection';
import { manifest } from './manifest';

jest.mock('@trezor/connect', () => ({
  __esModule: true,
  default: {
    init: jest.fn(() => Promise.resolve()),
    dispose: jest.fn(() => Promise.resolve()),
  },
}));
jest.mock('../utils/logging', () => ({
  logger: { info: jest.fn() },
}));

describe('Trezor native USB initialization', () => {
  beforeEach(() => jest.clearAllMocks());

  it('requests direct USB exclusively without Bridge or browser WebUSB', async () => {
    await initTrezorConnect();
    expect(TrezorConnect.init).toHaveBeenCalledWith({
      popup: false,
      transports: ['NodeUsbTransport'],
      debug: process.env.DEBUG_TREZOR === 'true',
      manifest,
    });
  });

  it('disposes the old transport before reinitializing with native USB', async () => {
    const restoreListeners = jest.fn();
    await reinitTrezorConnect(restoreListeners);
    expect(TrezorConnect.dispose).toHaveBeenCalledTimes(1);
    expect(TrezorConnect.init).toHaveBeenCalledWith(
      expect.objectContaining({ transports: ['NodeUsbTransport'] })
    );
    expect(
      (TrezorConnect.dispose as jest.Mock).mock.invocationCallOrder[0]
    ).toBeLessThan(restoreListeners.mock.invocationCallOrder[0]);
    expect(restoreListeners.mock.invocationCallOrder[0]).toBeLessThan(
      (TrezorConnect.init as jest.Mock).mock.invocationCallOrder[0]
    );
  });

  it('retains native USB policy even if disposing the old instance fails', async () => {
    (TrezorConnect.dispose as jest.Mock).mockRejectedValueOnce(
      new Error('USB closed')
    );
    await reinitTrezorConnect();
    expect(TrezorConnect.init).toHaveBeenCalledWith(
      expect.objectContaining({ transports: ['NodeUsbTransport'] })
    );
  });
});
