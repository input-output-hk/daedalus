/** @jest-environment node */
import { createNodeMetricsSampler } from './nodeMetricsSampler';
import {
  PULSE_POLL_MS,
  PULSE_WINDOW_MS,
} from '../../common/utils/pulseSamples';
import type { NodeMetricsReading } from '../../common/types/node-metrics.types';

const ok = (takenAt: number): NodeMetricsReading => ({
  status: 'ok',
  takenAt,
  metrics: {},
  maxBlockBodySize: 90112,
  tipAgeSeconds: null,
});

const settle = () =>
  new Promise((resolve) => jest.requireActual('timers').setImmediate(resolve));

const run = async (polls: number) => {
  for (let i = 0; i < polls; i += 1) {
    jest.advanceTimersByTime(PULSE_POLL_MS);
    await settle();
  }
};

describe('createNodeMetricsSampler', () => {
  beforeEach(() => {
    jest.useFakeTimers();
    jest.setSystemTime(1_000_000);
  });
  afterEach(() => jest.useRealTimers());

  const times = (sampler: ReturnType<typeof createNodeMetricsSampler>) =>
    sampler.readingsAfter(null).readings.map(({ takenAt }) => takenAt);

  it('reads at once and on every poll with nothing asking', async () => {
    const read = jest.fn(async () => ok(Date.now()));
    const sampler = createNodeMetricsSampler(read);
    sampler.start();
    await settle();
    await run(2);
    expect(times(sampler)).toEqual([1_000_000, 1_002_000, 1_004_000]);
    sampler.stop();
  });

  it('gives the readings after the one named', async () => {
    const sampler = createNodeMetricsSampler(async () => ok(Date.now()));
    sampler.start();
    await settle();
    await run(2);
    expect(sampler.readingsAfter(1_002_000)).toMatchObject({
      status: 'reading',
      continues: true,
      readings: [{ takenAt: 1_004_000 }],
    });
    expect(sampler.readingsAfter(1_004_000)).toMatchObject({
      continues: true,
      readings: [],
    });
    expect(sampler.readingsAfter(5)).toMatchObject({ continues: false });
    expect(sampler.readingsAfter(5).readings).toHaveLength(3);
    sampler.stop();
  });

  it('keeps no more than the window of readings', async () => {
    const sampler = createNodeMetricsSampler(async () => ok(Date.now()));
    sampler.start();
    await settle();
    await run((PULSE_WINDOW_MS / PULSE_POLL_MS) * 2);
    const held = times(sampler);
    expect(held).toHaveLength(PULSE_WINDOW_MS / PULSE_POLL_MS + 1);
    expect(held[held.length - 1] - held[0]).toBe(PULSE_WINDOW_MS);
    sampler.stop();
  });

  it('reports the status of the last read', async () => {
    const read = jest
      .fn<Promise<NodeMetricsReading>, []>()
      .mockResolvedValueOnce({ status: 'unavailable', reason: 'unreachable' })
      .mockResolvedValueOnce(ok(1))
      .mockRejectedValueOnce(new Error('unexpected'));
    const sampler = createNodeMetricsSampler(read);
    sampler.start();
    await settle();
    expect(sampler.readingsAfter(null).status).toBe('unreachable');
    await run(1);
    expect(sampler.readingsAfter(null).status).toBe('reading');
    await run(1);
    expect(sampler.readingsAfter(null).status).toBe('unreachable');
    expect(times(sampler)).toEqual([1]);
    sampler.stop();
  });

  it('stops polling when no metrics port is configured', async () => {
    const read = jest.fn(
      async (): Promise<NodeMetricsReading> => ({
        status: 'unavailable',
        reason: 'not-configured',
      })
    );
    const sampler = createNodeMetricsSampler(read);
    sampler.start();
    await settle();
    await run(3);
    expect(read).toHaveBeenCalledTimes(1);
    expect(jest.getTimerCount()).toBe(0);
    expect(sampler.readingsAfter(null).status).toBe('not-configured');
  });

  it('does not start a read while the previous one is waiting', async () => {
    const read = jest.fn(
      () => new Promise<NodeMetricsReading>(() => undefined)
    );
    const sampler = createNodeMetricsSampler(read);
    sampler.start();
    await run(3);
    expect(read).toHaveBeenCalledTimes(1);
    sampler.stop();
  });

  it('starts one timer, and none after stop', async () => {
    const read = jest.fn(async () => ok(Date.now()));
    const sampler = createNodeMetricsSampler(read);
    sampler.start();
    sampler.start();
    expect(jest.getTimerCount()).toBe(1);
    await settle();
    sampler.stop();
    await run(3);
    expect(jest.getTimerCount()).toBe(0);
    expect(read).toHaveBeenCalledTimes(1);
  });

  it('does not keep the process running', () => {
    jest.useRealTimers();
    const unref = jest.fn();
    const setIntervalSpy = jest
      .spyOn(global, 'setInterval')
      .mockReturnValue({ unref } as any);
    createNodeMetricsSampler(async () => ok(1)).start();
    expect(unref).toHaveBeenCalled();
    setIntervalSpy.mockRestore();
  });
});
