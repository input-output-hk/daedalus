import type {
  NodeMetricName,
  NodeMetricValues,
} from '../../../common/types/node-metrics.types';

// One reading of the node's metrics, timed by the main process.
export type PulseSample = {
  takenAt: number;
  metrics: NodeMetricValues;
};

// How far back the pulse looks, and how often it reads while its page is open.
export const PULSE_WINDOW_MS = 5 * 60 * 1000;
export const PULSE_POLL_MS = 2000;
// Two readings further apart than this, as after the computer slept, are not
// joined: nothing is known about what happened between them.
export const MAX_READING_GAP_MS = 15 * 1000;
// Throughput is shown once readings cover this long, so that the first figure
// is not a single block divided by a few seconds.
export const MIN_THROUGHPUT_SECONDS = 30;
// A node that adds more blocks than this in an interval, and more than one
// per second, is applying stored or fetched blocks faster than the network
// makes them: replaying its ledger after a start or catching up after a gap.
export const CATCH_UP_MIN_BLOCKS = 5;

// Counters only grow while the node runs; one that goes down was reset.
const COUNTERS: Array<NodeMetricName> = [
  'cumulativeTxs',
  'cumulativeTxBytes',
  'leiosFetchBodyGoodBytes',
  'leiosFetchTxsGoodBytes',
];

const value = (sample: PulseSample, name: NodeMetricName): number | null => {
  const reading = sample.metrics[name];
  return typeof reading === 'number' && Number.isFinite(reading)
    ? reading
    : null;
};

const delta = (
  from: PulseSample,
  to: PulseSample,
  name: NodeMetricName
): number | null => {
  const start = value(from, name);
  const end = value(to, name);
  return start == null || end == null ? null : end - start;
};

// Keeps the readings within the window of the newest one, oldest first. A
// reading no newer than the last one is dropped.
export const addPulseSample = (
  samples: Array<PulseSample>,
  sample: PulseSample,
  windowMs: number = PULSE_WINDOW_MS
): Array<PulseSample> => {
  const last = samples[samples.length - 1];
  if (last && sample.takenAt <= last.takenAt) return samples;
  const since = sample.takenAt - windowMs;
  return [...samples.filter(({ takenAt }) => takenAt >= since), sample];
};

export type PulseInterval = {
  from: PulseSample;
  to: PulseSample;
  seconds: number;
  // Neither a restart, a reset counter nor a gap lies between the readings.
  isContinuous: boolean;
  // The node was replaying or catching up, so its blocks and transactions
  // say nothing about the network's pace.
  isCatchingUp: boolean;
};

export const pulseIntervals = (
  samples: Array<PulseSample>
): Array<PulseInterval> =>
  samples.slice(1).map((to, index) => {
    const from = samples[index];
    const elapsed = to.takenAt - from.takenAt;
    const startedFrom = value(from, 'node_start_time');
    const startedTo = value(to, 'node_start_time');
    const restarted =
      startedFrom != null && startedTo != null && startedFrom !== startedTo;
    const reset = COUNTERS.some((name) => {
      const change = delta(from, to, name);
      return change != null && change < 0;
    });
    const seconds = elapsed / 1000;
    const blocks = delta(from, to, 'blockNum');
    return {
      from,
      to,
      seconds,
      isContinuous:
        elapsed > 0 && elapsed <= MAX_READING_GAP_MS && !restarted && !reset,
      isCatchingUp:
        blocks != null && blocks > Math.max(CATCH_UP_MIN_BLOCKS, seconds),
    };
  });

const usable = (interval: PulseInterval) =>
  interval.isContinuous && !interval.isCatchingUp;

export type PulseThroughput = {
  transactionsPerSecond: number;
  bytesPerSecond: number;
  // The time the figures cover: the sum of the intervals they were measured
  // over, which leaves out restarts, gaps and catching up.
  seconds: number;
};

// Transactions and their bytes per second, from the growth of the node's
// cumulative counters over the window. Null until the readings cover
// `MIN_THROUGHPUT_SECONDS`.
export const pulseThroughput = (
  samples: Array<PulseSample>
): PulseThroughput | null => {
  let seconds = 0;
  let transactions = 0;
  let bytes = 0;
  for (const interval of pulseIntervals(samples)) {
    const txs = delta(interval.from, interval.to, 'cumulativeTxs');
    const txBytes = delta(interval.from, interval.to, 'cumulativeTxBytes');
    if (usable(interval) && txs != null && txBytes != null) {
      seconds += interval.seconds;
      transactions += txs;
      bytes += txBytes;
    }
  }
  if (seconds < MIN_THROUGHPUT_SECONDS) return null;
  return {
    transactionsPerSecond: transactions / seconds,
    bytesPerSecond: bytes / seconds,
    seconds,
  };
};

// Whether the newest interval was a node catching up, so the view can say
// why it shows no new blocks.
export const isPulseCatchingUp = (samples: Array<PulseSample>): boolean => {
  const intervals = pulseIntervals(samples);
  const last = intervals[intervals.length - 1];
  return !!last && last.isContinuous && last.isCatchingUp;
};

export type PulseBlock = {
  // When the reading that first showed the block was taken.
  at: number;
  blockNum: number;
  // The block's size in bytes; null when several blocks arrived between two
  // readings, since the node reports the size of the latest one alone.
  bytes: number | null;
};

// The blocks the node added in the window, one per block number.
export const pulseBlocks = (samples: Array<PulseSample>): Array<PulseBlock> => {
  const blocks: Array<PulseBlock> = [];
  for (const interval of pulseIntervals(samples)) {
    const start = value(interval.from, 'blockNum');
    const added = delta(interval.from, interval.to, 'blockNum');
    if (usable(interval) && start != null && added != null && added > 0) {
      const size = value(interval.to, 'blockfetchclient_blocksize');
      for (let step = 1; step <= added; step++) {
        blocks.push({
          at: interval.to.takenAt,
          blockNum: start + step,
          bytes: step === added ? size : null,
        });
      }
    }
  }
  return blocks;
};

export type PulseEndorsement = {
  from: number;
  to: number;
  // Bytes of endorser block bodies and transactions the node fetched in the
  // interval because it needed them; transactions it already held are not
  // fetched, so this is not the size of the endorser blocks.
  bytes: number;
};

// The intervals in which the node fetched endorser block data. Empty when the
// node serves no Leios fetch metrics.
export const pulseEndorsements = (
  samples: Array<PulseSample>
): Array<PulseEndorsement> =>
  pulseIntervals(samples).flatMap((interval) => {
    const body = delta(interval.from, interval.to, 'leiosFetchBodyGoodBytes');
    const txs = delta(interval.from, interval.to, 'leiosFetchTxsGoodBytes');
    const bytes = (body ?? 0) + (txs ?? 0);
    return interval.isContinuous && (body != null || txs != null) && bytes > 0
      ? [{ from: interval.from.takenAt, to: interval.to.takenAt, bytes }]
      : [];
  });

// Throughput needs both cumulative counters, which not every node version
// reports.
export const hasThroughputMetrics = (samples: Array<PulseSample>): boolean =>
  samples.some(
    (sample) =>
      value(sample, 'cumulativeTxs') != null &&
      value(sample, 'cumulativeTxBytes') != null
  );

export const hasBlockMetrics = (samples: Array<PulseSample>): boolean =>
  samples.some((sample) => value(sample, 'blockNum') != null);

export const hasLeiosMetrics = (samples: Array<PulseSample>): boolean =>
  samples.some(
    (sample) =>
      value(sample, 'leiosFetchBodyGoodBytes') != null ||
      value(sample, 'leiosFetchTxsGoodBytes') != null
  );

export type PraosCeiling = {
  maxBlockBodySize: number;
  // The average time between blocks: the slot length over the active slot
  // coefficient.
  blockIntervalSeconds: number;
  // The most transaction data Praos carries: one largest block body per
  // average block interval.
  bytesPerSecond: number;
};

export const praosCeiling = ({
  maxBlockBodySize,
  slotLength,
  activeSlotCoefficient,
}: {
  maxBlockBodySize: number | null | undefined;
  slotLength: number | null | undefined;
  activeSlotCoefficient: number | null | undefined;
}): PraosCeiling | null => {
  const positive = (n: number | null | undefined): n is number =>
    typeof n === 'number' && Number.isFinite(n) && n > 0;
  if (
    !positive(maxBlockBodySize) ||
    !positive(slotLength) ||
    !positive(activeSlotCoefficient) ||
    activeSlotCoefficient > 1
  )
    return null;
  const blockIntervalSeconds = slotLength / activeSlotCoefficient;
  return {
    maxBlockBodySize,
    blockIntervalSeconds,
    bytesPerSecond: maxBlockBodySize / blockIntervalSeconds,
  };
};

// The wallet reports the active slot coefficient as a percentage.
export const activeSlotCoefficientFrom = (
  reported: { quantity: number; unit: string } | null | undefined
): number | null =>
  reported &&
  reported.unit === 'percent' &&
  Number.isFinite(reported.quantity) &&
  reported.quantity > 0 &&
  reported.quantity <= 100
    ? reported.quantity / 100
    : null;

export type BlockBodyLimitSource = 'wallet' | 'genesis';

// The wallet's block body limit in bytes when its unit is byte and it is a
// positive integer, otherwise null.
export const walletBlockBodyLimit = (
  reported: { quantity: number; unit?: string } | null | undefined
): number | null =>
  reported != null &&
  reported.unit === 'byte' &&
  Number.isInteger(reported.quantity) &&
  reported.quantity > 0
    ? reported.quantity
    : null;

// The block body limit in bytes and where it came from: the wallet's value
// when it is usable, otherwise the fallback read from genesis.
export const blockBodyLimitFrom = (
  reported: { quantity: number; unit?: string } | null | undefined,
  fallback: number | null
): { limit: number | null; source: BlockBodyLimitSource } => {
  const fromWallet = walletBlockBodyLimit(reported);
  return fromWallet != null
    ? { limit: fromWallet, source: 'wallet' }
    : { limit: fallback, source: 'genesis' };
};

export type PulsePropagation = {
  // Shares, from 0 to 1, of the node's recently fetched blocks that arrived
  // within 1, 3 and 5 seconds of the start of their slot. The node reports
  // them once it has fetched enough blocks.
  withinOneSecond: number | null;
  withinThreeSeconds: number | null;
  withinFiveSeconds: number | null;
  // Seconds from the start of the latest fetched block's slot until it
  // arrived.
  latestDelaySeconds: number | null;
};

const share = (sample: PulseSample, name: NodeMetricName): number | null => {
  const reading = value(sample, name);
  return reading == null ? null : Math.min(1, Math.max(0, reading));
};

export const pulsePropagation = (
  samples: Array<PulseSample>
): PulsePropagation | null => {
  const latest = samples[samples.length - 1];
  if (!latest) return null;
  const delay = value(latest, 'blockfetchclient_blockdelay');
  const propagation = {
    withinOneSecond: share(latest, 'blockfetchclient_blockdelay_cdfOne'),
    withinThreeSeconds: share(latest, 'blockfetchclient_blockdelay_cdfThree'),
    withinFiveSeconds: share(latest, 'blockfetchclient_blockdelay_cdfFive'),
    latestDelaySeconds: delay != null && delay >= 0 ? delay : null,
  };
  return Object.values(propagation).some((reading) => reading != null)
    ? propagation
    : null;
};
