import type {
  NodeMetricName,
  NodeMetricValues,
} from '../../../common/types/node-metrics.types';

// One reading of the node's metrics, timed by the main process.
export type PulseSample = {
  takenAt: number;
  metrics: NodeMetricValues;
  // How old the node's tip was, by its slot, when the reading was taken.
  tipAgeSeconds?: number | null;
};

// How far back the pulse looks, and how often it reads.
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
// A block that is older than this when it reaches the node's chain was made
// while the node was not following the network.
export const CATCH_UP_TIP_AGE_SECONDS = 60;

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
// reading taken at the same time as the last one is dropped. One taken
// earlier means the clock stepped back, so the window starts again from it.
export const addPulseSample = (
  samples: Array<PulseSample>,
  sample: PulseSample,
  windowMs: number = PULSE_WINDOW_MS
): Array<PulseSample> => {
  const last = samples[samples.length - 1];
  if (last && sample.takenAt === last.takenAt) return samples;
  if (last && sample.takenAt < last.takenAt) return [sample];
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

// Whether the node applied old blocks between the readings: it gave no block
// number yet, as before a starting node adds its first block; it added blocks
// faster than the network makes them; or the blocks it added were old.
const isCatchingUpBetween = (
  from: PulseSample,
  to: PulseSample,
  seconds: number
): boolean => {
  const blocks = delta(from, to, 'blockNum');
  if (blocks == null) return (delta(from, to, 'cumulativeTxs') ?? 0) > 0;
  const isOld = ({ tipAgeSeconds }: PulseSample) =>
    tipAgeSeconds != null && tipAgeSeconds > CATCH_UP_TIP_AGE_SECONDS;
  return (
    blocks > Math.max(CATCH_UP_MIN_BLOCKS, seconds) ||
    (blocks > 0 && isOld(to)) ||
    // The last blocks of catching up: the newest is recent, those before not.
    (blocks > 1 && isOld(from))
  );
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
    return {
      from,
      to,
      seconds,
      isContinuous:
        elapsed > 0 && elapsed <= MAX_READING_GAP_MS && !restarted && !reset,
      isCatchingUp: isCatchingUpBetween(from, to, seconds),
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
  // The transactions and their bytes applied over that time.
  transactions: number;
  bytes: number;
};

const throughputTotals = (samples: Array<PulseSample>) => {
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
  return { seconds, transactions, bytes };
};

// Transactions and their bytes per second, from the growth of the node's
// cumulative counters over the window. Null until the readings cover
// `MIN_THROUGHPUT_SECONDS`.
export const pulseThroughput = (
  samples: Array<PulseSample>
): PulseThroughput | null => {
  const { seconds, transactions, bytes } = throughputTotals(samples);
  if (seconds < MIN_THROUGHPUT_SECONDS) return null;
  return {
    transactionsPerSecond: transactions / seconds,
    bytesPerSecond: bytes / seconds,
    seconds,
    transactions,
    bytes,
  };
};

// The seconds of readings throughput can be measured over so far, which the
// view counts up to `MIN_THROUGHPUT_SECONDS`.
export const pulseMeasuredSeconds = (samples: Array<PulseSample>): number =>
  throughputTotals(samples).seconds;

// When the node's transaction counter last rose: the time of `to` when the
// interval from `from` is usable and the counter grew across it, otherwise
// `previous`. When `to` was taken before `from`, the clock stepped back, and
// a time after `to` is dropped. The store keeps the result beyond the window.
export const pulseLastTransactionsAt = (
  previous: number | null,
  from: PulseSample | undefined,
  to: PulseSample
): number | null => {
  if (!from) return previous;
  if (to.takenAt < from.takenAt)
    return previous != null && previous > to.takenAt ? null : previous;
  const [interval] = pulseIntervals([from, to]);
  const txs = delta(from, to, 'cumulativeTxs');
  return interval && usable(interval) && txs != null && txs > 0
    ? to.takenAt
    : previous;
};

// Whether the newest interval was a node catching up, so the view can say
// why it shows no new blocks.
export const isPulseCatchingUp = (samples: Array<PulseSample>): boolean => {
  const intervals = pulseIntervals(samples);
  const last = intervals[intervals.length - 1];
  return !!last && last.isContinuous && last.isCatchingUp;
};

// Readings that begin within this long of the window's start cover the
// window, since the store keeps one reading every `PULSE_POLL_MS`.
const FULL_WINDOW_SLACK_MS = 2 * PULSE_POLL_MS;

// When the readings in view began, while they cover less than the window;
// null once they cover all of it.
export const pulseReadingsSince = (
  samples: Array<PulseSample>,
  windowMs: number = PULSE_WINDOW_MS
): number | null => {
  const first = samples[0];
  const latest = samples[samples.length - 1];
  if (!first || !latest) return null;
  return first.takenAt > latest.takenAt - windowMs + FULL_WINDOW_SLACK_MS
    ? first.takenAt
    : null;
};

// What the node applied with a ranking block, read from the counters either
// side of its arrival.
//   empty       no transactions applied
//   own         its own transactions: no more bytes applied than its size,
//               since a block holds its transactions and a header
//   certifying  more transaction bytes applied than its size: a ranking
//               block that carries an endorser block's certificate carries no
//               transactions of its own (CIP-164, "Protocol Flow", step 5),
//               so what was applied is the endorser block's
//   unknown     transactions applied, but the reading held more than one
//               block, or a metric was missing
export type PulseBlockKind = 'empty' | 'own' | 'certifying' | 'unknown';

// Block numbers from `first` to `last` that arrived in one reading.
export type PulseBlockRange = {
  first: number;
  last: number;
};

export type PulseBlock = {
  // When the reading that first showed the block was taken.
  at: number;
  blockNum: number;
  // The block's size in bytes. The node reports the size of the latest block
  // alone, so this is null for a block that arrived with later ones.
  bytes: number | null;
  kind: PulseBlockKind;
  // How many blocks arrived after it in the same reading, and the blocks of
  // that reading when there was more than one.
  lag: number;
  together: PulseBlockRange | null;
  // What was applied with the block, when it arrived alone.
  transactions: number | null;
  transactionBytes: number | null;
  // Seconds from the start of its slot until it arrived, for the latest block
  // of a reading.
  delaySeconds: number | null;
};

// A certified endorser block: the transactions and their bytes applied with
// the ranking block that certified it.
export type PulseCertificate = {
  at: number;
  // The certifying block, or the last of blocks that arrived together.
  blockNum: number;
  transactions: number;
  bytes: number;
  together: PulseBlockRange | null;
};

export type PulseTimeline = {
  blocks: Array<PulseBlock>;
  certificates: Array<PulseCertificate>;
  // The mean time between the arrivals of blocks in the window.
  meanGapMs: number | null;
};

const blockKind = (
  added: number,
  transactions: number | null,
  transactionBytes: number | null,
  size: number | null
): PulseBlockKind => {
  if (transactions === 0) return 'empty';
  if (
    added > 1 ||
    transactions == null ||
    transactionBytes == null ||
    size == null
  )
    return 'unknown';
  return transactionBytes > size ? 'certifying' : 'own';
};

// The blocks the node added in the window, one per block number, and the
// endorser blocks they certified. Blocks that arrived in one reading share
// its transactions, which cannot be divided between them; they are given one
// certificate, at the last of them, when more bytes were applied than those
// blocks could hold under `blockBodyLimit`.
export const pulseTimeline = (
  samples: Array<PulseSample>,
  blockBodyLimit: number | null
): PulseTimeline => {
  const blocks: Array<PulseBlock> = [];
  const certificates: Array<PulseCertificate> = [];
  for (const interval of pulseIntervals(samples)) {
    const start = value(interval.from, 'blockNum');
    const added = delta(interval.from, interval.to, 'blockNum');
    if (usable(interval) && start != null && added != null && added > 0) {
      const { to } = interval;
      const size = value(to, 'blockfetchclient_blocksize');
      const delay = value(to, 'blockfetchclient_blockdelay');
      const transactions = delta(interval.from, to, 'cumulativeTxs');
      const transactionBytes = delta(interval.from, to, 'cumulativeTxBytes');
      const kind = blockKind(added, transactions, transactionBytes, size);
      const together =
        added > 1 ? { first: start + 1, last: start + added } : null;
      for (let step = 1; step <= added; step++) {
        const isLast = step === added;
        blocks.push({
          at: to.takenAt,
          blockNum: start + step,
          bytes: isLast ? size : null,
          kind,
          lag: added - step,
          together,
          transactions: added === 1 ? transactions : null,
          transactionBytes: added === 1 ? transactionBytes : null,
          delaySeconds: isLast && delay != null && delay >= 0 ? delay : null,
        });
      }
      if (kind === 'certifying')
        certificates.push({
          at: to.takenAt,
          blockNum: start + 1,
          transactions,
          bytes: transactionBytes,
          together: null,
        });
      else if (
        kind === 'unknown' &&
        together &&
        transactions != null &&
        transactionBytes != null &&
        size != null &&
        blockBodyLimit != null &&
        transactionBytes > size + (added - 1) * blockBodyLimit
      )
        certificates.push({
          at: to.takenAt,
          blockNum: together.last,
          transactions,
          bytes: transactionBytes,
          together,
        });
    }
  }
  // A rollback can bring a block number back. The later block with that
  // number is the one the node now holds, so only it is kept, with its
  // certificate if it has one.
  const latestAt = new Map(blocks.map(({ blockNum, at }) => [blockNum, at]));
  const isLatest = ({ blockNum, at }: { blockNum: number; at: number }) =>
    latestAt.get(blockNum) === at;
  const kept = blocks.filter(isLatest);
  const gaps = kept
    .slice(1)
    .map(({ at }, index) => at - kept[index].at)
    .filter((gap) => gap > 0);
  return {
    blocks: kept,
    certificates: certificates.filter(isLatest),
    meanGapMs: gaps.length
      ? gaps.reduce((sum, gap) => sum + gap, 0) / gaps.length
      : null,
  };
};

// Every stroke stands at least this share of its register, so a small block
// is easy to see.
export const PULSE_STROKE_FLOOR = 1 / 3;

// The share of its register a ranking block's stroke fills: the floor, and
// above it the square root of its size against the reference, so a block four
// times larger rises twice as far. A block whose size is not known stands at
// half the register.
export const rankingStrokeShare = (
  bytes: number | null,
  reference: number | null
): number =>
  bytes == null || reference == null || !(reference > 0)
    ? 0.5
    : PULSE_STROKE_FLOOR +
      (1 - PULSE_STROKE_FLOOR) *
        Math.sqrt(Math.min(Math.max(bytes, 0), reference) / reference);

// The share of its register an endorser stroke fills, from the bytes applied
// with the block that certified it against the largest such figure in view.
export const endorserStrokeShare = (bytes: number, largest: number): number =>
  PULSE_STROKE_FLOOR +
  (1 - PULSE_STROKE_FLOOR) *
    Math.sqrt(
      largest > 0 ? Math.min(Math.max(bytes, 0), largest) / largest : 1
    );

export type PulseFigures = {
  blockNum: number | null;
  epoch: number | null;
  slotInEpoch: number | null;
  // When the node started, in milliseconds since the Unix epoch.
  nodeStartedAt: number | null;
  // Transactions, and their bytes, applied since the node started.
  totalTransactions: number | null;
  totalTransactionBytes: number | null;
  mempoolTransactions: number | null;
  volatileEndorserBlocks: number | null;
  immutableEndorserBlocks: number | null;
  // Endorser block bodies and transactions fetched since the node started.
  endorserDataFetched: number | null;
};

// The node's figures from the newest reading.
export const pulseFigures = (samples: Array<PulseSample>): PulseFigures => {
  const latest = samples[samples.length - 1];
  const read = (name: NodeMetricName) => (latest ? value(latest, name) : null);
  const started = read('node_start_time');
  const body = read('leiosFetchBodyGoodBytes');
  const txs = read('leiosFetchTxsGoodBytes');
  return {
    blockNum: read('blockNum'),
    epoch: read('epoch'),
    slotInEpoch: read('slotInEpoch'),
    nodeStartedAt: started == null ? null : started * 1000,
    totalTransactions: read('cumulativeTxs'),
    totalTransactionBytes: read('cumulativeTxBytes'),
    mempoolTransactions: read('txsInMempool'),
    volatileEndorserBlocks: read('leiosDbVolatileEbs'),
    immutableEndorserBlocks: read('leiosDbImmutableEbs'),
    endorserDataFetched:
      body == null && txs == null ? null : (body ?? 0) + (txs ?? 0),
  };
};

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

// The node keeps the delays of up to this many blocks, one per slot, for its
// propagation shares, and reports the shares once it has fetched this many
// blocks since it started.
export const PROPAGATION_SAMPLE_SIZE = 1080;
export const PROPAGATION_MIN_SAMPLES = 45;

// Praos assumes a block diffuses within about 5 s, and the published target
// is about 95 % of the network within that time. The 5 s share is judged
// against that line; under 90 % is a step this view sets for "well below",
// not a protocol or security limit. No line exists for 1 s or 3 s.
export const PROPAGATION_LINE_SECONDS = 5;
export const PROPAGATION_LINE = 0.95;
export const PROPAGATION_WELL_BELOW = 0.9;

// `on`: at or above the line. `below`: under it. `well`: under the step.
export type PropagationLevel = 'on' | 'below' | 'well';

export const propagationLevel = (
  withinFiveSeconds: number | null
): PropagationLevel | null => {
  if (withinFiveSeconds == null) return null;
  if (withinFiveSeconds < PROPAGATION_WELL_BELOW) return 'well';
  return withinFiveSeconds < PROPAGATION_LINE ? 'below' : 'on';
};

// The throughput bar's scale leaves room past the larger of the measured rate
// and the Praos ceiling, and the measured stroke is labelled with its ratio to
// Praos once it is clearly above it.
const THROUGHPUT_SCALE_HEADROOM = 1.15;
const PRAOS_RATIO_SHOWN_ABOVE = 1.05;

export type ThroughputComparison = {
  // The bytes per second at the end of the bar.
  scale: number;
  // The measured rate over the Praos ceiling, when it is above
  // `PRAOS_RATIO_SHOWN_ABOVE`.
  timesPraos: number | null;
};

export const throughputComparison = (
  measuredBytesPerSecond: number | null,
  praosBytesPerSecond: number | null
): ThroughputComparison => {
  const measured = measuredBytesPerSecond ?? 0;
  const praos = praosBytesPerSecond ?? 0;
  return {
    scale: Math.max(measured, praos) * THROUGHPUT_SCALE_HEADROOM || 1,
    timesPraos:
      praos > 0 && measured > praos * PRAOS_RATIO_SHOWN_ABOVE
        ? measured / praos
        : null,
  };
};
