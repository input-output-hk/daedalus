/** @jest-environment node */
import {
  handleNodeMetricsRequests,
  nodeMetricsChannel,
  stopNodeMetricsSampling,
} from './nodeMetricsChannel';
import { createNodeMetricsReader } from '../utils/nodeMetrics';
import { PULSE_POLL_MS } from '../../common/utils/pulseSamples';

let mockIsDojo = true;
jest.mock('../config', () => ({
  get isDojo() {
    return mockIsDojo;
  },
}));
jest.mock('./lib/MainIpcChannel', () => ({
  MainIpcChannel: class {
    onRequest = jest.fn();
  },
}));
jest.mock('../utils/nodeMetrics', () => ({
  createNodeMetricsReader: jest.fn(),
}));

const settle = () =>
  new Promise((resolve) => jest.requireActual('timers').setImmediate(resolve));

describe('handleNodeMetricsRequests', () => {
  const onRequest = nodeMetricsChannel.onRequest as jest.Mock;
  const createReader = createNodeMetricsReader as jest.Mock;
  let read: jest.Mock;

  beforeEach(() => {
    mockIsDojo = true;
    onRequest.mockClear();
    createReader.mockReset();
    let takenAt = 0;
    read = jest.fn(async () => ({
      status: 'ok',
      takenAt: (takenAt += 1),
      metrics: {},
    }));
    createReader.mockReturnValue(read);
    jest.useFakeTimers();
  });
  afterEach(() => {
    stopNodeMetricsSampling();
    jest.useRealTimers();
  });

  it('starts no timer and answers nothing outside a Dojo build', () => {
    mockIsDojo = false;
    handleNodeMetricsRequests();
    expect(jest.getTimerCount()).toBe(0);
    expect(createReader).not.toHaveBeenCalled();
    expect(onRequest).not.toHaveBeenCalled();
  });

  it('reads before any request and answers after the time asked', async () => {
    handleNodeMetricsRequests();
    await settle();
    jest.advanceTimersByTime(PULSE_POLL_MS);
    await settle();
    expect(read).toHaveBeenCalledTimes(2);
    const [[answer]] = onRequest.mock.calls;
    await expect(answer({ after: 1 })).resolves.toMatchObject({
      continues: true,
      readings: [{ takenAt: 2 }],
    });
    for (const request of [undefined, null, {}, { after: '1' }])
      await expect(answer(request)).resolves.toMatchObject({
        continues: false,
        readings: [{ takenAt: 1 }, { takenAt: 2 }],
      });
  });

  it('stops reading when asked to', async () => {
    handleNodeMetricsRequests();
    await settle();
    stopNodeMetricsSampling();
    jest.advanceTimersByTime(PULSE_POLL_MS * 3);
    expect(read).toHaveBeenCalledTimes(1);
  });
});
