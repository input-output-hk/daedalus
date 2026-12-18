import TrezorConnect from '@trezor/connect';
import log from 'electron-log-daedalus';
import { initTrezorConnect } from '../trezor/connection';
import type { HardwareWalletChannels } from '../ipc/createHardwareWalletIPCChannels';
import {
  HardwareWalletOperationCancelled,
  HardwareWalletService,
} from './HardwareWalletService';

jest.mock('@trezor/connect', () => ({
  __esModule: true,
  default: {
    removeAllListeners: jest.fn(),
    cancel: jest.fn(),
    dispose: jest.fn(() => Promise.resolve()),
    on: jest.fn(),
    getFeatures: jest.fn(),
    cardanoSignTransaction: jest.fn(),
  },
  DEVICE: {
    CONNECT: 'device-connect',
    CONNECT_UNACQUIRED: 'device-connect_unacquired',
    DISCONNECT: 'device-disconnect',
    CHANGED: 'device-changed',
  },
  DEVICE_EVENT: 'device-event',
  TRANSPORT: { ERROR: 'transport-error', START: 'transport-start' },
  TRANSPORT_EVENT: 'transport-event',
  UI: {
    REQUEST_PASSPHRASE: 'request-passphrase',
    SELECT_DEVICE: 'ui-select_device',
  },
  UI_EVENT: 'ui-event',
}));
jest.mock('../trezor/connection', () => ({
  initTrezorConnect: jest.fn(() => Promise.resolve()),
  reinitTrezorConnect: jest.fn(() => Promise.resolve()),
}));
jest.mock('../ipc/electronStoreConversation', () => ({
  requestElectronStore: jest.fn(),
}));
jest.mock('electron-log-daedalus', () => ({
  __esModule: true,
  default: {
    debug: jest.fn(),
    info: jest.fn(),
    warn: jest.fn(),
    error: jest.fn(),
  },
}));
jest.mock('@ledgerhq/hw-transport-node-hid-noevents', () => ({
  __esModule: true,
  default: { open: jest.fn(), list: jest.fn() },
  getDevices: jest.fn(),
}));
jest.mock('@cardano-foundation/ledgerjs-hw-app-cardano', () => ({
  __esModule: true,
  default: class {},
  AddressType: {},
  MessageAddressFieldType: {},
  utils: {},
}));
jest.mock('../config', () => ({
  dappRuntimeConfig: {
    cip30Enabled: true,
    dappSandboxPackageCluster: 'preprod',
  },
  dappLaunchPolicy: { hardwareConnectorEnabled: jest.fn(() => true) },
}));

type TransportListener = (event: { type: string; payload?: unknown }) => void;

const setup = async () => {
  const handlers = new Map<string, (request?: unknown) => Promise<unknown>>();
  const send = jest.fn(() => Promise.resolve(undefined));
  const channels = new Proxy(
    {},
    {
      get: (_target, name: string) => ({
        onRequest: (handler) => handlers.set(name, handler),
        send,
      }),
    }
  ) as HardwareWalletChannels;
  const service = new HardwareWalletService();
  await service.register(channels);
  await handlers.get('handleInitTrezorConnectChannel')!();
  const listenerFor = (event: string) =>
    (TrezorConnect.on as jest.Mock).mock.calls.find(
      ([name]) => name === event
    )![1] as TransportListener;
  return {
    service,
    handlers,
    listener: listenerFor('transport-event'),
    deviceListener: listenerFor('device-event'),
    uiListener: listenerFor('ui-event'),
    send,
  };
};

const transportError = (payload: Record<string, unknown>) => ({
  type: 'transport-error',
  payload,
});
const refused = { apiType: 'usb', error: 'Network request failed' };
const timedOut = { apiType: 'usb', error: 'Aborted by timeout' };
const unreadableDevice = {
  type: 'unreadable',
  path: 'unreadable-path',
  label: 'Unreadable device',
  error: 'LIBUSB_ERROR_ACCESS',
};
const cancelledCall = {
  success: false,
  payload: { code: 'Method_Cancel', error: 'Cancelled' },
};
const transportRequest = { isTrezor: true, devicePath: 'remembered-path' };
const connectedFeatures = {
  success: true,
  payload: {
    device_id: 'trezor-id',
    model: 'T',
    label: 'Test device',
    major_version: 2,
    minor_version: 9,
    patch_version: 4,
  },
};
const emptySelection = {
  type: 'ui-select_device',
  payload: { webusb: false, devices: [] },
};
// What the real logger writes: the message text and the filtered data.
const written = (text: string) =>
  (log.info as jest.Mock).mock.calls
    .map(([, entry]) => entry as { message: string; data: unknown })
    .filter(({ message }) => message.includes(text));
const errorLines = () => written('Received TRANSPORT_EVENT: transport-error');
const summaryLines = () => written('transport-error repeated');

describe('HardwareWalletService Trezor transport errors', () => {
  beforeEach(() => {
    jest.clearAllMocks();
    (TrezorConnect.cancel as jest.Mock).mockReset();
    (TrezorConnect.getFeatures as jest.Mock).mockReset();
    (TrezorConnect.cardanoSignTransaction as jest.Mock).mockReset();
    jest.spyOn(Date, 'now').mockReturnValue(1000);
  });
  afterEach(() => jest.restoreAllMocks());

  it('listens before native USB initialization can emit a transport failure', async () => {
    (initTrezorConnect as jest.Mock).mockImplementationOnce(async () => {
      const listener = (TrezorConnect.on as jest.Mock).mock.calls.find(
        ([name]) => name === 'transport-event'
      )?.[1] as TransportListener;
      expect(listener).toBeDefined();
      listener(
        transportError({
          apiType: 'usb',
          error: 'Transport initialization failed',
        })
      );
    });
    const { send } = await setup();
    expect(send).toHaveBeenCalledWith(
      expect.objectContaining({
        deviceType: 'trezor',
        error: expect.any(Object),
      }),
      expect.anything()
    );
  });

  it('forwards unreadable discovery errors and cancels a pending device call', async () => {
    const { handlers, deviceListener, send } = await setup();
    (TrezorConnect.getFeatures as jest.Mock).mockImplementationOnce(
      () =>
        new Promise((resolve) => {
          (TrezorConnect.cancel as jest.Mock).mockImplementationOnce(() =>
            resolve(cancelledCall)
          );
        })
    );
    const request = handlers.get('getHardwareWalletTransportChannel')!(
      transportRequest
    );
    expect(() =>
      deviceListener({
        type: 'device-connect_unacquired',
        payload: unreadableDevice,
      })
    ).not.toThrow();
    await expect(request).rejects.toEqual(cancelledCall.payload);
    expect(TrezorConnect.cancel).toHaveBeenCalledWith('Method_Cancel');
    expect(send).toHaveBeenCalledTimes(1);
    expect(send).toHaveBeenCalledWith(
      {
        deviceType: 'trezor',
        error: { payload: { error: 'Trezor USB connection unavailable' } },
      },
      expect.anything()
    );
  });

  it.each(['remembered-path', null])(
    'cancels an already unreadable selection (path: %s)',
    async (devicePath) => {
      const { handlers, uiListener, send } = await setup();
      (TrezorConnect.getFeatures as jest.Mock).mockImplementationOnce(
        () =>
          new Promise((resolve) => {
            (TrezorConnect.cancel as jest.Mock).mockImplementationOnce(() =>
              resolve(cancelledCall)
            );
            uiListener({
              type: 'ui-select_device',
              payload: { webusb: false, devices: [unreadableDevice] },
            });
          })
      );
      await expect(
        handlers.get('getHardwareWalletTransportChannel')!({
          isTrezor: true,
          devicePath,
        })
      ).rejects.toEqual(cancelledCall.payload);
      expect(TrezorConnect.cancel).toHaveBeenCalledWith('Method_Cancel');
      expect(send).toHaveBeenCalledWith(
        expect.objectContaining({
          deviceType: 'trezor',
          error: expect.any(Object),
        }),
        expect.anything()
      );
    }
  );

  it('releases an absent remembered-device probe and accepts a later retry', async () => {
    const { handlers, uiListener, send } = await setup();
    (TrezorConnect.getFeatures as jest.Mock)
      .mockImplementationOnce(
        () =>
          new Promise((resolve) => {
            (TrezorConnect.cancel as jest.Mock).mockImplementationOnce(() =>
              resolve(cancelledCall)
            );
            uiListener({
              type: 'ui-select_device',
              payload: { webusb: false, devices: [] },
            });
          })
      )
      .mockResolvedValueOnce({
        success: true,
        payload: {
          device_id: 'trezor-id',
          model: 'T',
          label: 'Test device',
          major_version: 2,
          minor_version: 9,
          patch_version: 4,
        },
      });
    const request = handlers.get('getHardwareWalletTransportChannel')!;
    await expect(request(transportRequest)).rejects.toEqual(
      cancelledCall.payload
    );
    expect(send).not.toHaveBeenCalled();
    await expect(request(transportRequest)).resolves.toEqual({
      deviceId: 'trezor-id',
      deviceType: 'trezor',
      deviceModel: 'T',
      deviceName: 'Test device',
      path: 'remembered-path',
      firmwareVersion: '2.9.4',
    });
    expect(TrezorConnect.cancel).toHaveBeenCalledTimes(1);
  });

  it.each([null, undefined])(
    'keeps a call without a path waiting for a late connection (path: %s)',
    async (devicePath) => {
      const { handlers, uiListener, deviceListener, send } = await setup();
      let connect: () => void = () => undefined;
      (TrezorConnect.getFeatures as jest.Mock).mockImplementationOnce(
        () =>
          new Promise((resolve) => {
            connect = () => resolve(connectedFeatures);
          })
      );
      const request = handlers.get('getHardwareWalletTransportChannel')!({
        isTrezor: true,
        devicePath,
      });
      let settled = false;
      const observedRequest = request.then((result) => {
        settled = true;
        return result;
      });
      uiListener(emptySelection);
      await Promise.resolve();
      expect(TrezorConnect.cancel).not.toHaveBeenCalled();
      expect(send).not.toHaveBeenCalled();
      expect(settled).toBe(false);

      deviceListener({
        type: 'device-connect',
        payload: {
          type: 'acquired',
          id: 'trezor-id',
          path: 'new-path',
          label: 'Test device',
          features: { model: 'T' },
        },
      });
      // Connect resolves its pending device selection on this connection.
      connect();
      await expect(observedRequest).resolves.toMatchObject({
        deviceId: 'trezor-id',
      });
      expect(TrezorConnect.cancel).not.toHaveBeenCalled();
    }
  );

  it('does not let a background probe cancel an overlapping interactive call', async () => {
    const { handlers, uiListener } = await setup();
    let finishInteractive: () => void = () => undefined;
    (TrezorConnect.getFeatures as jest.Mock)
      .mockImplementationOnce(
        () =>
          new Promise((resolve) => {
            finishInteractive = () => resolve(connectedFeatures);
          })
      )
      .mockImplementationOnce(
        () =>
          new Promise((resolve) => {
            (TrezorConnect.cancel as jest.Mock).mockImplementationOnce(() =>
              resolve(cancelledCall)
            );
          })
      );
    const request = handlers.get('getHardwareWalletTransportChannel')!;
    const interactive = request({ isTrezor: true, devicePath: null });
    const probe = request(transportRequest);
    uiListener(emptySelection);
    expect(TrezorConnect.cancel).not.toHaveBeenCalled();
    finishInteractive();
    await expect(interactive).resolves.toMatchObject({ deviceId: 'trezor-id' });
    uiListener(emptySelection);
    await expect(probe).rejects.toEqual(cancelledCall.payload);
    expect(TrezorConnect.cancel).toHaveBeenCalledTimes(1);
  });

  it('cleans up an interactive call that rejects before another probe starts', async () => {
    const { handlers, uiListener } = await setup();
    (TrezorConnect.getFeatures as jest.Mock)
      .mockRejectedValueOnce(new Error('Device disconnected'))
      .mockImplementationOnce(
        () =>
          new Promise((resolve) => {
            (TrezorConnect.cancel as jest.Mock).mockImplementationOnce(() =>
              resolve(cancelledCall)
            );
            uiListener(emptySelection);
          })
      );
    const request = handlers.get('getHardwareWalletTransportChannel')!;
    await expect(request({ isTrezor: true, devicePath: null })).rejects.toThrow(
      'Device disconnected'
    );
    await expect(request(transportRequest)).rejects.toEqual(
      cancelledCall.payload
    );
    expect(TrezorConnect.cancel).toHaveBeenCalledTimes(1);
  });

  it('does not let a background probe cancel pending transaction signing', async () => {
    const { handlers, uiListener } = await setup();
    let finishSigning: () => void = () => undefined;
    (TrezorConnect.cardanoSignTransaction as jest.Mock).mockImplementationOnce(
      () =>
        new Promise((resolve) => {
          finishSigning = () => resolve({ success: true });
        })
    );
    (TrezorConnect.getFeatures as jest.Mock).mockImplementationOnce(
      () =>
        new Promise((resolve) => {
          (TrezorConnect.cancel as jest.Mock).mockImplementationOnce(() =>
            resolve(cancelledCall)
          );
        })
    );
    const signing = handlers.get('signTransactionTrezorChannel')!({});
    const probe = handlers.get('getHardwareWalletTransportChannel')!(
      transportRequest
    );
    uiListener(emptySelection);
    expect(TrezorConnect.cancel).not.toHaveBeenCalled();
    finishSigning();
    await expect(signing).resolves.toEqual({ success: true });
    uiListener(emptySelection);
    await expect(probe).rejects.toEqual(cancelledCall.payload);
    expect(TrezorConnect.cancel).toHaveBeenCalledTimes(1);
  });

  it('does not treat a normally unacquired device as a USB failure', async () => {
    const { deviceListener, send } = await setup();
    deviceListener({
      type: 'device-connect_unacquired',
      payload: { type: 'unacquired', path: 'unacquired-path' },
    });
    expect(TrezorConnect.cancel).not.toHaveBeenCalled();
    expect(send).not.toHaveBeenCalled();
  });

  it('logs and forwards a run of identical errors once without cancelling', async () => {
    const { listener, send } = await setup();
    for (let i = 0; i < 5; i++) listener(transportError(refused));
    expect(errorLines()).toHaveLength(1);
    expect(errorLines()[0].message).toContain('Network request failed');
    expect(errorLines()[0].data).toEqual({ apiType: 'usb' });
    expect(send).toHaveBeenCalledTimes(1);
    expect(TrezorConnect.cancel).not.toHaveBeenCalled();
  });

  it('logs a changed error with a summary of the repeats before it', async () => {
    const { listener, send } = await setup();
    const now = jest.spyOn(Date, 'now');
    now.mockReturnValue(1000);
    listener(transportError(refused));
    now.mockReturnValue(4000);
    listener(transportError(refused));
    listener(transportError(refused));
    listener(transportError(timedOut));
    expect(errorLines()).toHaveLength(2);
    expect(errorLines()[1].message).toContain('Aborted by timeout');
    expect(summaryLines()).toHaveLength(1);
    expect(summaryLines()[0].message).toContain(
      'repeated 2 more times over 3s'
    );
    expect(summaryLines()[0].message).toContain('Network request failed');
    expect(send).toHaveBeenCalledTimes(2);
  });

  it('logs one summary with the count when the transport starts again', async () => {
    const { listener, send } = await setup();
    listener(transportError(refused));
    listener(transportError(refused));
    listener(transportError(refused));
    listener({ type: 'transport-start', payload: {} });
    listener({ type: 'transport-start', payload: {} });
    expect(summaryLines()).toHaveLength(1);
    expect(summaryLines()[0].message).toContain('repeated 2 more times');
    listener(transportError(refused));
    expect(errorLines()).toHaveLength(2);
    expect(send).toHaveBeenCalledTimes(2);
  });

  it('logs the summary when the listeners are reset and when it is disposed', async () => {
    const { service, handlers, listener } = await setup();
    listener(transportError(refused));
    listener(transportError(refused));
    await handlers.get('handleInitTrezorConnectChannel')!();
    expect(summaryLines()).toHaveLength(1);
    listener(transportError(timedOut));
    listener(transportError(timedOut));
    await service.dispose();
    expect(summaryLines()).toHaveLength(2);
    expect(summaryLines()[1].message).toContain('Aborted by timeout');
  });

  it('cancels the active operation once on an error other than a refused connection', async () => {
    const { service, listener } = await setup();
    let finish: () => void = () => undefined;
    const { withTrezorOperation } = service as unknown as {
      withTrezorOperation: (execute: () => Promise<void>) => Promise<void>;
    };
    const operation = withTrezorOperation(
      () =>
        new Promise<void>((resolve) => {
          finish = resolve;
        })
    );
    listener(transportError(timedOut));
    listener(transportError(timedOut));
    finish();
    await expect(operation).rejects.toBeInstanceOf(
      HardwareWalletOperationCancelled
    );
    expect(TrezorConnect.cancel).toHaveBeenCalledTimes(1);
    expect(TrezorConnect.cancel).toHaveBeenCalledWith('Method_Cancel');
  });

  it('does not cancel on a refused bridge connection', async () => {
    const { listener } = await setup();
    listener(transportError(refused));
    listener(transportError(refused));
    expect(TrezorConnect.cancel).not.toHaveBeenCalled();
  });
});
