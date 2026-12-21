import NetworkPulseStore from './NetworkPulseStore';
import { nodeMetricsChannel } from '../ipc/nodeMetricsChannel';
import { PULSE_POLL_MS } from '../utils/networkPulse';
import type { StoresMap } from './index';

jest.mock('../ipc/nodeMetricsChannel', () => ({
  nodeMetricsChannel: { request: jest.fn() },
}));

const request = nodeMetricsChannel.request as jest.Mock;

const reading = (takenAt: number, blockNum: number) => ({
  status: 'ok',
  takenAt,
  maxBlockBodySize: 90112,
  metrics: { node_start_time: 1, blockNum },
});

const createStore = (extraParameters: Record<string, unknown> = {}) => {
  const store = new NetworkPulseStore({} as any, {} as any, {} as any);
  store.configure({
    networkStatus: {
      slotLength: 1,
      getNetworkParametersRequest: {
        result: {
          activeSlotCoefficient: { quantity: 5, unit: 'percent' },
          ...extraParameters,
        },
      },
    },
  } as unknown as StoresMap);
  return store;
};

// Lets the pending reading resolve and its result apply.
const settle = () =>
  new Promise((resolve) => jest.requireActual('timers').setImmediate(resolve));

describe('NetworkPulseStore', () => {
  const originalIsDojo = global.isDojo;
  beforeEach(() => {
    global.isDojo = true;
    jest.useFakeTimers();
  });
  afterEach(() => {
    global.isDojo = originalIsDojo;
    jest.useRealTimers();
  });

  it('reads at once and then on every poll while reading', async () => {
    let takenAt = 1000;
    request.mockImplementation(async () => reading((takenAt += 2000), 7));
    const store = createStore();
    store.startReading();
    await settle();
    expect(store.samples).toHaveLength(1);
    jest.advanceTimersByTime(PULSE_POLL_MS);
    await settle();
    expect(store.samples).toHaveLength(2);
    expect(store.status).toBe('reading');
    expect(store.latestReadingAt).toBe(5000);
    store.stopReading();
  });

  it('stops polling and forgets its readings when the last reader stops', async () => {
    request.mockImplementation(async () => reading(Date.now(), 7));
    const store = createStore();
    store.startReading();
    store.startReading();
    await settle();
    store.stopReading();
    jest.advanceTimersByTime(PULSE_POLL_MS);
    await settle();
    expect(request).toHaveBeenCalledTimes(2);
    store.stopReading();
    expect(store.samples).toEqual([]);
    expect(store.status).toBe('idle');
    jest.advanceTimersByTime(PULSE_POLL_MS * 5);
    await settle();
    expect(request).toHaveBeenCalledTimes(2);
  });

  it('does not start a read while the previous one is waiting', async () => {
    request.mockImplementation(() => new Promise(() => undefined));
    const store = createStore();
    store.startReading();
    jest.advanceTimersByTime(PULSE_POLL_MS * 3);
    expect(request).toHaveBeenCalledTimes(1);
    store.stopReading();
  });

  it('reports a build without a metrics port and a node that does not answer', async () => {
    const store = createStore();
    request.mockResolvedValueOnce({
      status: 'unavailable',
      reason: 'not-configured',
    });
    store.startReading();
    await settle();
    expect(store.status).toBe('not-configured');
    request.mockRejectedValueOnce(new Error('no handler'));
    jest.advanceTimersByTime(PULSE_POLL_MS);
    await settle();
    expect(store.status).toBe('unreachable');
    store.stopReading();
  });

  it('applies no reading that arrives after reading stopped', async () => {
    let answer: (value: unknown) => void = () => undefined;
    request.mockImplementation(
      () =>
        new Promise((resolve) => {
          answer = resolve;
        })
    );
    const store = createStore();
    store.startReading();
    store.stopReading();
    answer(reading(1000, 7));
    await settle();
    expect(store.samples).toEqual([]);
  });

  it('reads nothing outside a Dojo build', () => {
    global.isDojo = false;
    const store = createStore();
    store.startReading();
    jest.advanceTimersByTime(PULSE_POLL_MS * 3);
    expect(request).not.toHaveBeenCalled();
    expect(store.status).toBe('idle');
  });

  it('derives the Praos ceiling from the genesis limit and the network parameters', async () => {
    request.mockImplementation(async () => reading(Date.now(), 7));
    const store = createStore();
    expect(store.praos).toBeNull();
    store.startReading();
    await settle();
    expect(store.praos).toEqual({
      maxBlockBodySize: 90112,
      blockIntervalSeconds: 20,
      bytesPerSecond: 4505.6,
    });
    store.stopReading();
  });

  it('prefers the wallet block body limit over the genesis limit', async () => {
    request.mockImplementation(async () => reading(Date.now(), 7));
    const store = createStore({
      maximumBlockBodySize: { quantity: 180224, unit: 'byte' },
    });
    store.startReading();
    await settle();
    expect(store.blockBodyLimit).toBe(180224);
    expect(store.blockBodyLimitSource).toBe('wallet');
    expect(store.praos?.maxBlockBodySize).toBe(180224);
    store.stopReading();
  });

  it.each([
    ['a quantity of zero', { quantity: 0, unit: 'byte' }],
    ['a negative quantity', { quantity: -1, unit: 'byte' }],
    ['a fractional quantity', { quantity: 1024.5, unit: 'byte' }],
    ['another unit', { quantity: 180224, unit: 'kilobyte' }],
    ['no value', undefined],
  ])(
    'keeps the genesis limit and source for %s from the wallet',
    async (_name, maximumBlockBodySize) => {
      request.mockImplementation(async () => reading(Date.now(), 7));
      const store = createStore({ maximumBlockBodySize });
      store.startReading();
      await settle();
      expect(store.blockBodyLimit).toBe(90112);
      expect(store.blockBodyLimitSource).toBe('genesis');
      store.stopReading();
    }
  );
});
