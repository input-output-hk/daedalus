import { PULSE_POLL_MS, addPulseSample } from '../../common/utils/pulseSamples';
import type {
  NodeMetricsReading,
  NodeMetricsReply,
  NodeMetricsSample,
  NodeMetricsStatus,
} from '../../common/types/node-metrics.types';

// Reads the node's metrics every `PULSE_POLL_MS` and keeps the pulse's window
// of readings. The timer belongs to the main process because Chromium slows
// the timers of a covered or minimized window to about one a minute.
export const createNodeMetricsSampler = (
  read: () => Promise<NodeMetricsReading>
) => {
  let samples: Array<NodeMetricsSample> = [];
  let status: NodeMetricsStatus = 'reading';
  let timer: ReturnType<typeof setInterval> | null = null;
  let isReading = false;

  const stop = () => {
    if (timer) clearInterval(timer);
    timer = null;
  };

  const sample = async () => {
    // A read still waiting on a slow node is not overtaken by the next one.
    if (isReading) return;
    isReading = true;
    try {
      const reading = await read();
      if (reading.status === 'ok') {
        // eslint-disable-next-line @typescript-eslint/no-unused-vars
        const { status: _ok, ...taken } = reading;
        status = 'reading';
        // The same rule as the renderer's: after the clock steps back, the
        // window starts again.
        samples = addPulseSample(samples, taken);
      } else {
        status = reading.reason;
        // A build that names no metrics port never will.
        if (status === 'not-configured') stop();
      }
    } catch {
      status = 'unreachable';
    } finally {
      isReading = false;
    }
  };

  return {
    start: () => {
      if (timer) return;
      timer = setInterval(sample, PULSE_POLL_MS);
      // The readings alone do not keep the process running.
      (timer as unknown as { unref?: () => void }).unref?.();
      sample();
    },
    stop,
    // The readings taken after the one at `after`. All of them when that one
    // is not held: the renderer has none, its newest has left the window, or
    // the clock stepped back since.
    readingsAfter: (after: number | null): NodeMetricsReply => {
      const index = samples.findIndex(({ takenAt }) => takenAt === after);
      return {
        status,
        continues: index >= 0,
        readings: samples.slice(index + 1),
      };
    },
  };
};
