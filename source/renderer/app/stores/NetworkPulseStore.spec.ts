import NetworkPulseStore from './NetworkPulseStore';
import { nodeMetricsChannel } from '../ipc/nodeMetricsChannel';
import { PULSE_POLL_MS, PULSE_WINDOW_MS } from '../utils/networkPulse';
import { createNodeMetricsSampler } from '../../../main/utils/nodeMetricsSampler';
import type { NodeMetricsReading } from '../../../common/types/node-metrics.types';
import type { StoresMap } from './index';

jest.mock('../ipc/nodeMetricsChannel', () => ({
  nodeMetricsChannel: { request: jest.fn() },
}));

const request = nodeMetricsChannel.request as jest.Mock;

const sampleAt = (takenAt: number, blockNum: number) => ({
  takenAt,
  maxBlockBodySize: 90112,
  tipAgeSeconds: null,
  metrics: { node_start_time: 1, blockNum },
});

// A reply holding one reading that follows the one asked after.
const reply = (sample: object) => ({
  status: 'reading',
  continues: true,
  readings: [sample],
});

const reading = (takenAt: number, blockNum: number) =>
  reply(sampleAt(takenAt, blockNum));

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
      return reply({
        ...sampleAt(1000 + index * 2000, 100 + index),
        tipAgeSeconds: 5000,
      });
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
      return reply({
        ...sampleAt(takenAt, 7),
        metrics: { node_start_time: 1, blockNum: 7, cumulativeTxs },
      });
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
      return reply({
        ...sampleAt(takenAt, 7),
        metrics: { node_start_time: 1, blockNum: 7, cumulativeTxs },
      });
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
      status: 'not-configured',
      continues: false,
      readings: [],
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

describe('NetworkPulseStore with the main process sampler', () => {
  const originalIsDojo = global.isDojo;
  let sampler: ReturnType<typeof createNodeMetricsSampler>;
  let clockOffset: number;
  let reads: number;
  let unreachable: boolean;
  const stores: Array<NetworkPulseStore> = [];

  // One transaction of 100 bytes a second.
  const read = async (): Promise<NodeMetricsReading> => {
    if (unreachable) return { status: 'unavailable', reason: 'unreachable' };
    reads += 1;
    return {
      status: 'ok',
      ...sampleAt(Date.now() + clockOffset, 7),
      metrics: {
        node_start_time: 1,
        blockNum: 7,
        cumulativeTxs: reads * 2,
        cumulativeTxBytes: reads * 200,
      },
    };
  };

  // Runs the sampler for this long, leaving each read to resolve.
  const run = async (ms: number) => {
    for (let passed = 0; passed < ms; passed += PULSE_POLL_MS) {
      jest.advanceTimersByTime(PULSE_POLL_MS);
      await settle();
    }
  };

  // A store whose own timer never fires, as in a throttled window: it asks
  // only when told to.
  const openThrottledStore = async () => {
    const store = createStore();
    stores.push(store);
    store.setup();
    clearInterval(store._pollTimer);
    await settle();
    return store;
  };

  const ask = async (store: NetworkPulseStore) => {
    await store._read();
  };

  const times = (store: NetworkPulseStore) =>
    store.samples.map(({ takenAt }) => takenAt);
  const heldByMain = () =>
    sampler.readingsAfter(null).readings.map(({ takenAt }) => takenAt);

  beforeEach(async () => {
    global.isDojo = true;
    jest.useFakeTimers();
    jest.setSystemTime(1_000_000);
    clockOffset = 0;
    reads = 0;
    unreachable = false;
    sampler = createNodeMetricsSampler(read);
    request.mockReset();
    request.mockImplementation(async ({ after }) =>
      sampler.readingsAfter(after)
    );
    sampler.start();
    await settle();
  });

  afterEach(() => {
    stores.splice(0).forEach((store) => store.teardown());
    sampler.stop();
    global.isDojo = originalIsDojo;
    jest.useRealTimers();
  });

  it('catches up on every reading taken while it did not ask', async () => {
    const store = await openThrottledStore();
    expect(store.samples).toHaveLength(1);
    await run(60000);
    await ask(store);
    expect(store.samples).toHaveLength(31);
    expect(times(store)).toEqual(heldByMain());
    expect(store.throughput).toMatchObject({
      seconds: 60,
      transactions: 60,
      bytes: 6000,
    });
    expect(store.lastTransactionsAt).toBe(1_060_000);
    expect(store.maxBlockBodySize).toBe(90112);
  });

  it('asks for the readings after its newest', async () => {
    const store = await openThrottledStore();
    await run(10000);
    await ask(store);
    await ask(store);
    expect(request.mock.calls.map(([{ after }]) => after)).toEqual([
      null,
      1_000_000,
      1_010_000,
    ]);
  });

  it('adds no reading twice when it asks again', async () => {
    const store = await openThrottledStore();
    await run(10000);
    await ask(store);
    await ask(store);
    await run(PULSE_POLL_MS);
    await ask(store);
    expect(times(store)).toEqual(heldByMain());
    expect(store.samples).toHaveLength(7);
  });

  it('gives a reloaded window every reading held', async () => {
    await run(20000);
    const store = await openThrottledStore();
    expect(times(store)).toEqual(heldByMain());
    expect(store.samples).toHaveLength(11);
  });

  it('holds the window after asking for longer than it', async () => {
    const store = await openThrottledStore();
    await run(PULSE_WINDOW_MS * 2);
    await ask(store);
    expect(times(store)).toEqual(heldByMain());
    expect(store.samples).toHaveLength(PULSE_WINDOW_MS / PULSE_POLL_MS + 1);
  });

  it.each([
    ['further than the time since it asked', -60000],
    ['less than the time since it asked', -5500],
  ])(
    'starts again with main when the clock steps back %s',
    async (_case, step) => {
      const store = await openThrottledStore();
      await run(10000);
      await ask(store);
      clockOffset = step;
      await run(20000);
      await ask(store);
      expect(times(store)).toEqual(heldByMain());
      expect(store.samples).toHaveLength(10);
      expect(store.latestReadingAt).toBe(1_030_000 + step);
      await ask(store);
      expect(times(store)).toEqual(heldByMain());
    }
  );

  it('drops the readings main dropped when the clock stepped back unseen', async () => {
    const store = await openThrottledStore();
    await run(10000);
    await ask(store);
    await run(10000);
    // The first reading after the step is still later than the newest the
    // store holds.
    clockOffset = -3000;
    await run(10000);
    await ask(store);
    expect(times(store)).toEqual(heldByMain());
    expect(store.samples).toHaveLength(5);
  });

  it('shows the status of the last read and keeps its readings', async () => {
    const store = await openThrottledStore();
    unreachable = true;
    await run(PULSE_POLL_MS);
    await ask(store);
    expect(store.status).toBe('unreachable');
    expect(store.samples).toHaveLength(1);
    unreachable = false;
    await run(PULSE_POLL_MS);
    await ask(store);
    expect(store.status).toBe('reading');
    expect(store.samples).toHaveLength(2);
  });
});
