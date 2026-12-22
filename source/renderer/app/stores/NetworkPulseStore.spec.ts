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
    request.mockReset();
    global.isDojo = true;
    jest.useFakeTimers();
  });
  afterEach(() => {
    global.isDojo = originalIsDojo;
    jest.useRealTimers();
  });

  it('reads at once and then on every poll without a page', async () => {
    let takenAt = 1000;
    request.mockImplementation(async () => reading((takenAt += 2000), 7));
    const store = createStore();
    store.setup();
    await settle();
    expect(store.samples).toHaveLength(1);
    jest.advanceTimersByTime(PULSE_POLL_MS);
    await settle();
    expect(store.samples).toHaveLength(2);
    expect(store.status).toBe('reading');
    expect(store.latestReadingAt).toBe(5000);
    store.teardown();
  });

  it('keeps adding readings on every poll from setup alone', async () => {
    let takenAt = 1000;
    request.mockImplementation(async () => reading((takenAt += 2000), 7));
    const store = createStore();
    store.setup();
    await settle();
    jest.advanceTimersByTime(PULSE_POLL_MS * 2);
    await settle();
    jest.advanceTimersByTime(PULSE_POLL_MS);
    await settle();
    expect(store.samples.length).toBeGreaterThanOrEqual(2);
    const before = request.mock.calls.length;
    jest.advanceTimersByTime(PULSE_POLL_MS);
    await settle();
    expect(request.mock.calls.length).toBe(before + 1);
    expect(store.samples.length).toBeGreaterThan(2);
    store.teardown();
  });

  it('says the node is catching up while it adds a few old blocks', async () => {
    let index = 0;
    request.mockImplementation(async () => {
      index += 1;
      return {
        ...reading(1000 + index * 2000, 100 + index),
        tipAgeSeconds: 5000,
      };
    });
    const store = createStore();
    store.setup();
    await settle();
    jest.advanceTimersByTime(PULSE_POLL_MS);
    await settle();
    expect(store.isCatchingUp).toBe(true);
    store.teardown();
  });

  it('keeps when the transaction counter last rose, beyond the window', async () => {
    const counts = [100, 100, 130, 130];
    let index = 0;
    request.mockImplementation(async () => {
      const takenAt = index === 3 ? 400000 : 1000 + index * 2000;
      const cumulativeTxs = counts[index];
      index += 1;
      return {
        ...reading(takenAt, 7),
        metrics: { node_start_time: 1, blockNum: 7, cumulativeTxs },
      };
    });
    const store = createStore();
    store.setup();
    await settle();
    expect(store.lastTransactionsAt).toBeNull();
    jest.advanceTimersByTime(PULSE_POLL_MS);
    await settle();
    expect(store.lastTransactionsAt).toBeNull();
    jest.advanceTimersByTime(PULSE_POLL_MS);
    await settle();
    expect(store.lastTransactionsAt).toBe(5000);
    jest.advanceTimersByTime(PULSE_POLL_MS);
    await settle();
    expect(store.samples).toHaveLength(1);
    expect(store.lastTransactionsAt).toBe(5000);
    store.teardown();
  });

  it('starts its window again when the clock steps back, and keeps reading', async () => {
    const times = [1000, 3000, 2000, 4000];
    const counts = [100, 130, 130, 130];
    let index = 0;
    request.mockImplementation(async () => {
      const takenAt = times[index];
      const cumulativeTxs = counts[index];
      index += 1;
      return {
        ...reading(takenAt, 7),
        metrics: { node_start_time: 1, blockNum: 7, cumulativeTxs },
      };
    });
    const store = createStore();
    store.setup();
    await settle();
    jest.advanceTimersByTime(PULSE_POLL_MS);
    await settle();
    expect(store.lastTransactionsAt).toBe(3000);
    jest.advanceTimersByTime(PULSE_POLL_MS);
    await settle();
    expect(store.samples.map(({ takenAt }) => takenAt)).toEqual([2000]);
    expect(store.latestReadingAt).toBe(2000);
    expect(store.lastTransactionsAt).toBeNull();
    jest.advanceTimersByTime(PULSE_POLL_MS);
    await settle();
    expect(store.samples.map(({ takenAt }) => takenAt)).toEqual([2000, 4000]);
    store.teardown();
  });

  it('keeps no more readings than the window holds', async () => {
    let takenAt = 0;
    request.mockImplementation(async () => reading((takenAt += 60000), 7));
    const store = createStore();
    store.setup();
    for (let i = 0; i < 10; i += 1) {
      await settle();
      jest.advanceTimersByTime(PULSE_POLL_MS);
    }
    await settle();
    expect(store.samples.length).toBeLessThanOrEqual(6);
    store.teardown();
  });

  it('stops reading at teardown', async () => {
    request.mockImplementation(async () => reading(Date.now(), 7));
    const store = createStore();
    store.setup();
    await settle();
    expect(request).toHaveBeenCalledTimes(1);
    store.teardown();
    jest.advanceTimersByTime(PULSE_POLL_MS * 5);
    await settle();
    expect(request).toHaveBeenCalledTimes(1);
  });

  it('does not start a read while the previous one is waiting', async () => {
    request.mockImplementation(() => new Promise(() => undefined));
    const store = createStore();
    store.setup();
    jest.advanceTimersByTime(PULSE_POLL_MS * 3);
    expect(request).toHaveBeenCalledTimes(1);
    store.teardown();
  });

  it('reports a build without a metrics port and a node that does not answer', async () => {
    const store = createStore();
    request.mockResolvedValueOnce({
      status: 'unavailable',
      reason: 'not-configured',
    });
    store.setup();
    await settle();
    expect(store.status).toBe('not-configured');
    request.mockRejectedValueOnce(new Error('no handler'));
    jest.advanceTimersByTime(PULSE_POLL_MS);
    await settle();
    expect(store.status).toBe('unreachable');
    store.teardown();
  });

  it('applies no reading that arrives after teardown', async () => {
    let answer: (value: unknown) => void = () => undefined;
    request.mockImplementation(
      () =>
        new Promise((resolve) => {
          answer = resolve;
        })
    );
    const store = createStore();
    store.setup();
    store.teardown();
    answer(reading(1000, 7));
    await settle();
    expect(store.samples).toEqual([]);
  });

  it('reads nothing outside a Dojo build', () => {
    global.isDojo = false;
    const store = createStore();
    store.setup();
    jest.advanceTimersByTime(PULSE_POLL_MS * 3);
    expect(request).not.toHaveBeenCalled();
    expect(store.samples).toEqual([]);
  });

  it('derives the Praos ceiling from the genesis limit and the network parameters', async () => {
    request.mockImplementation(async () => reading(Date.now(), 7));
    const store = createStore();
    expect(store.praos).toBeNull();
    store.setup();
    await settle();
    expect(store.praos).toEqual({
      maxBlockBodySize: 90112,
      blockIntervalSeconds: 20,
      bytesPerSecond: 4505.6,
    });
    store.teardown();
  });

  it('prefers the wallet block body limit over the genesis limit', async () => {
    request.mockImplementation(async () => reading(Date.now(), 7));
    const store = createStore({
      maximumBlockBodySize: { quantity: 180224, unit: 'byte' },
    });
    store.setup();
    await settle();
    expect(store.blockBodyLimit).toBe(180224);
    expect(store.blockBodyLimitSource).toBe('wallet');
    expect(store.praos?.maxBlockBodySize).toBe(180224);
    store.teardown();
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
      store.setup();
      await settle();
      expect(store.blockBodyLimit).toBe(90112);
      expect(store.blockBodyLimitSource).toBe('genesis');
      store.teardown();
    }
  );
});
