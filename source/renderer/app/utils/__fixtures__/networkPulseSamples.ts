// Readings for the network pulse's stories and specs. The busy network is a
// reading of a Dojo node on Musashi, continued in its own pattern to fill the
// window; the quiet network and the first minute after a start are seeded
// simulations with the same network's figures. Every value is a metric the
// node serves, under the name it serves it.
import busyReading from './network-pulse-busy-reading.json';
import { mulberry32 } from '../../components/network-pulse/networkPulseBrush';
import {
  PULSE_POLL_MS,
  PULSE_WINDOW_MS,
  hasBlockMetrics,
  hasThroughputMetrics,
  isPulseCatchingUp,
  praosCeiling,
  pulseFigures,
  pulseLastTransactionsAt,
  pulseMeasuredSeconds,
  pulsePropagation,
  pulseReadingsSince,
  pulseThroughput,
  pulseTimeline,
} from '../networkPulse';
import type {
  BlockBodyLimitSource,
  PraosCeiling,
  PropagationLevel,
  PulseFigures,
  PulsePropagation,
  PulseSample,
  PulseThroughput,
  PulseTimeline,
} from '../networkPulse';
import type { NodeMetricValues } from '../../../../common/types/node-metrics.types';

export type PulseFixture = {
  samples: Array<PulseSample>;
  // When the node's transaction counter last rose, as the store keeps it.
  lastTransactionsAt: number | null;
};

type Shares = Pick<
  NodeMetricValues,
  | 'blockfetchclient_blockdelay_cdfOne'
  | 'blockfetchclient_blockdelay_cdfThree'
  | 'blockfetchclient_blockdelay_cdfFive'
>;

// The time of the busy reading's last row.
export const BUSY_READING_END =
  Date.parse(busyReading.source.firstReadingAt) +
  busyReading.rows[busyReading.rows.length - 1][0] * 1000;

const NODE_RUNNING_MS = (2 * 3600 + 14 * 60) * 1000;
const EPOCH = 15;
// The latest block's slot in its epoch at the end of the busy reading.
const BUSY_SLOT_IN_EPOCH = 10850;

// Shares on the line, below it and well below it, with the latest block's
// delay in each case.
const SHARES_ON: Shares = {
  blockfetchclient_blockdelay_cdfOne: 0.9213,
  blockfetchclient_blockdelay_cdfThree: 0.9981,
  blockfetchclient_blockdelay_cdfFive: 0.9991,
};
const SHARES_BELOW: Record<'below' | 'well', Shares> = {
  below: {
    blockfetchclient_blockdelay_cdfOne: 0.6875,
    blockfetchclient_blockdelay_cdfThree: 0.8912,
    blockfetchclient_blockdelay_cdfFive: 0.9316,
  },
  well: {
    blockfetchclient_blockdelay_cdfOne: 0.4407,
    blockfetchclient_blockdelay_cdfThree: 0.7731,
    blockfetchclient_blockdelay_cdfFive: 0.8417,
  },
};
const LATEST_DELAY_BELOW = { below: 3.62, well: 6.84 };

const lastTransactionsIn = (samples: Array<PulseSample>): number | null =>
  samples.reduce<number | null>(
    (at, sample, index) =>
      pulseLastTransactionsAt(at, samples[index - 1], sample),
    null
  );

// One row of the busy reading: [seconds after its first row, blockNum,
// blockfetchclient_blocksize, cumulativeTxs, cumulativeTxBytes,
// leiosFetchBodyGoodBytes, leiosFetchTxsGoodBytes, leiosDbVolatileEbs,
// leiosDbImmutableEbs, txsInMempool, blockfetchclient_blockdelay].
type Row = Array<number>;

type Arrival = {
  at: number;
  num: number;
  size: number;
  txs: number;
  txBytes: number;
  delay: number;
};

// The busy reading covers 181 s of the window. The 119 s before it repeat
// blocks of the reading in its own pattern: [seconds before its last row,
// block copied]. The last is the reading's own first block, whose size the
// reading gives; it is taken to carry what the reading's other blocks of that
// size carry.
const BEFORE: Array<[number, number]> = [
  [-294, 15711],
  [-275, 15707],
  [-258, 15712],
  [-237, 15705],
  [-216, 15709],
  [-198, 15708],
];

// The busy network: the reading's rows over the last 181 s of the window and
// a reading every 2 s before them. With `together`, the reading at which block
// 15,706 arrived is left out, so 15,706 and 15,707 arrive in one reading.
export const busyPulse = ({
  now = BUSY_READING_END,
  together = false,
}: {
  now?: number;
  together?: boolean;
} = {}): PulseFixture => {
  const end = busyReading.rows[busyReading.rows.length - 1][0];
  const reading: Array<Row> = busyReading.rows.map(([seconds, ...rest]) => [
    seconds - end,
    ...rest,
  ]);
  const first = reading[0];
  const arrivals: Array<Arrival> = [];
  for (let i = 1; i < reading.length; i++) {
    const [a, b] = [reading[i - 1], reading[i]];
    if (b[1] !== a[1])
      arrivals.push({
        at: b[0],
        num: b[1],
        size: b[2],
        txs: b[3] - a[3],
        txBytes: b[4] - a[4],
        delay: b[10],
      });
  }
  const byNum = new Map(arrivals.map((arrival) => [arrival.num, arrival]));
  const before: Array<Arrival> = BEFORE.map(([at, copy], k) => ({
    ...byNum.get(copy),
    at,
    num: first[1] - BEFORE.length + 1 + k,
  }));
  Object.assign(before[before.length - 1], {
    size: first[2],
    delay: first[10],
  });
  const rows: Array<Row> = [];
  for (let at = -PULSE_WINDOW_MS / 1000; at < first[0]; at += 2) {
    const later = before.filter((b) => b.at > at);
    const arrived = before.filter((b) => b.at <= at);
    const last = arrived[arrived.length - 1];
    rows.push([
      at,
      first[1] - later.length,
      last ? last.size : 865,
      first[3] - later.reduce((sum, b) => sum + b.txs, 0),
      first[4] - later.reduce((sum, b) => sum + b.txBytes, 0),
      first[5],
      first[6],
      first[7],
      first[8] - later.filter((b) => b.txBytes > b.size).length,
      reading[(rows.length * 7) % reading.length][9],
      last ? last.delay : 0.5,
    ]);
  }
  const all = [...before, ...arrivals];
  const slotOf = (num: number) => {
    const arrival = all.find((b) => b.num === num);
    return (
      BUSY_SLOT_IN_EPOCH +
      Math.round((arrival ? arrival.at : -320) - all[all.length - 1].at)
    );
  };
  const nodeStart = now - NODE_RUNNING_MS;
  let samples: Array<PulseSample> = [...rows, ...reading].map((row) => ({
    takenAt: now + row[0] * 1000,
    metrics: {
      blockNum: row[1],
      epoch: EPOCH,
      slotInEpoch: slotOf(row[1]),
      blockfetchclient_blocksize: row[2],
      blockfetchclient_blockdelay: row[10],
      cumulativeTxs: row[3],
      cumulativeTxBytes: row[4],
      leiosFetchBodyGoodBytes: row[5],
      leiosFetchTxsGoodBytes: row[6],
      leiosDbVolatileEbs: row[7],
      leiosDbImmutableEbs: row[8],
      txsInMempool: row[9],
      node_start_time: nodeStart / 1000,
      ...busyReading.shares,
    },
  }));
  if (together) {
    const index = samples.findIndex(
      ({ metrics }) => metrics.blockNum === 15706
    );
    samples = [...samples.slice(0, index), ...samples.slice(index + 1)];
  }
  return { samples, lastTransactionsAt: lastTransactionsIn(samples) };
};

type Simulation = {
  shares: () => number;
  metrics: NodeMetricValues;
  samples: Array<PulseSample>;
  nextBlockAt: number;
};

// Each new block moves the shares a little toward their level, as one block
// entering and one leaving the node's window would.
const walkShares = ({ shares, metrics }: Simulation) => {
  let previous = 0;
  for (const name of Object.keys(SHARES_ON) as Array<keyof Shares>) {
    const target = SHARES_ON[name];
    const step = Math.min(0.0018, (1 - target) * 0.8);
    let next =
      metrics[name] + (target - metrics[name]) * 0.25 + (shares() - 0.5) * step;
    next = Math.min(1, Math.max(previous, next));
    metrics[name] = Number(next.toFixed(4));
    previous = next;
  }
};

const simulate = (
  now: number,
  {
    seed,
    start,
    firstBlockAt,
    metrics,
    walk,
    afterBlock,
    beforeReading,
  }: {
    seed: number;
    start: number;
    firstBlockAt: number;
    metrics: NodeMetricValues;
    walk: boolean;
    afterBlock?: (simulation: Simulation) => void;
    beforeReading?: (simulation: Simulation, takenAt: number) => void;
  }
): Array<PulseSample> => {
  const rng = mulberry32(seed);
  const gap = () => 12000 + rng() * 11000;
  const simulation: Simulation = {
    shares: mulberry32(164),
    metrics,
    samples: [],
    nextBlockAt: firstBlockAt,
  };
  for (let takenAt = start; takenAt <= now; takenAt += PULSE_POLL_MS) {
    if (simulation.nextBlockAt <= takenAt) {
      const slots = Math.round(gap() / 1000);
      metrics.blockNum += 1;
      metrics.slotNum += slots;
      metrics.slotInEpoch += slots;
      metrics.blockfetchclient_blockdelay = Number(
        (0.3 + rng() * 0.45).toFixed(3)
      );
      if (walk) walkShares(simulation);
      metrics.blockfetchclient_blocksize = 865;
      simulation.nextBlockAt = takenAt + gap();
      afterBlock?.(simulation);
    }
    beforeReading?.(simulation, takenAt);
    simulation.samples.push({ takenAt, metrics: { ...metrics } });
  }
  // The latest block is numbered as on the network at the time.
  const offset = 15226 - metrics.blockNum;
  return simulation.samples.map((sample) => ({
    ...sample,
    metrics: { ...sample.metrics, blockNum: sample.metrics.blockNum + offset },
  }));
};

const IDLE_METRICS: NodeMetricValues = {
  blockNum: 15000,
  slotNum: 686212 - 300,
  slotInEpoch: 38212 - 300,
  epoch: EPOCH,
  blockfetchclient_blocksize: 865,
  blockfetchclient_blockdelay: 0.52,
  cumulativeTxs: 1233345,
  cumulativeTxBytes: 1628435313,
  leiosDbVolatileEbs: 19,
  leiosDbImmutableEbs: 3171,
  leiosFetchBodyGoodBytes: 38912004,
  leiosFetchTxsGoodBytes: 1402627499,
  txsInMempool: 0,
};

// The quiet network: an empty block every 12 to 23 s, no transactions in the
// window, the last one seen 12 min before, and the node's endorser block store
// settling.
export const quietPulse = (now: number): PulseFixture => {
  const start = now - PULSE_WINDOW_MS;
  const settles = [
    start + 61000,
    start + 133000,
    start + 197000,
    start + 262000,
  ];
  const samples = simulate(now, {
    seed: 11,
    start,
    firstBlockAt: start + 9000,
    walk: true,
    metrics: {
      ...IDLE_METRICS,
      ...SHARES_ON,
      node_start_time: (now - NODE_RUNNING_MS) / 1000,
    },
    // The latest block in the window arrived 0.49 s after its slot began.
    afterBlock: ({ metrics, nextBlockAt }) => {
      if (nextBlockAt > now - PULSE_POLL_MS)
        metrics.blockfetchclient_blockdelay = 0.49;
    },
    beforeReading: ({ metrics }, takenAt) => {
      if (settles.length && settles[0] <= takenAt) {
        settles.shift();
        metrics.leiosDbVolatileEbs -= 1;
        if (settles.length % 2 === 0) metrics.leiosDbImmutableEbs += 1;
      }
    },
  });
  const latest = samples[samples.length - 1];
  latest.metrics = { ...latest.metrics, ...SHARES_ON };
  return { samples, lastTransactionsAt: now - 744000 };
};

// The first minute after the node started: 24 s of readings, one block, and
// no propagation shares yet.
export const firstMinutePulse = (now: number): PulseFixture => ({
  samples: simulate(now, {
    seed: 5,
    start: now - 24000,
    firstBlockAt: now - 8000,
    walk: false,
    metrics: {
      ...IDLE_METRICS,
      cumulativeTxs: 2140,
      cumulativeTxBytes: 3104229,
      leiosDbVolatileEbs: 18,
      leiosDbImmutableEbs: 3173,
      leiosFetchBodyGoodBytes: 61240,
      leiosFetchTxsGoodBytes: 1874113,
      blockfetchclient_blockdelay: 0.95,
      node_start_time: (now - 31000) / 1000,
    },
  }),
  lastTransactionsAt: null,
});

// The same readings with the node's latest shares below the 95 % line or
// under 90 %, and a latest block that took longer.
export const withPropagation = (
  fixture: PulseFixture,
  level: Exclude<PropagationLevel, 'on'>
): PulseFixture => {
  const samples = [...fixture.samples];
  const latest = samples[samples.length - 1];
  samples[samples.length - 1] = {
    ...latest,
    metrics: {
      ...latest.metrics,
      ...SHARES_BELOW[level],
      blockfetchclient_blockdelay: LATEST_DELAY_BELOW[level],
    },
  };
  return { ...fixture, samples };
};

// The same readings, one earlier, followed by one in which an empty block
// arrived.
export const withEmptyBlock = (fixture: PulseFixture): PulseFixture => {
  const latest = fixture.samples[fixture.samples.length - 1];
  return {
    ...fixture,
    samples: [
      ...fixture.samples.map((sample) => ({
        ...sample,
        takenAt: sample.takenAt - PULSE_POLL_MS,
      })),
      {
        takenAt: latest.takenAt,
        metrics: {
          ...latest.metrics,
          blockNum: latest.metrics.blockNum + 1,
          blockfetchclient_blocksize: 865,
        },
      },
    ],
  };
};

// Musashi's genesis block body limit, and its slot length and active slot
// coefficient: one block every 20 s on average.
export const MUSASHI_BLOCK_BODY_LIMIT = 90112;
const MUSASHI_SLOT_SECONDS = 1;
const MUSASHI_ACTIVE_SLOT_COEFFICIENT = 0.05;

export type PulseReadingProps = {
  latestReadingAt: number | null;
  throughput: PulseThroughput | null;
  measuredSeconds: number;
  praos: PraosCeiling | null;
  blockBodyLimit: number | null;
  blockBodyLimitSource: BlockBodyLimitSource;
  timeline: PulseTimeline;
  figures: PulseFigures;
  readingsSince: number | null;
  lastTransactionsAt: number | null;
  hasThroughputMetrics: boolean;
  hasBlockMetrics: boolean;
  isCatchingUp: boolean;
  propagation: PulsePropagation | null;
};

// What the page is drawn from, derived from a fixture as the store derives
// it from its readings.
export const pulseReadingProps = ({
  samples,
  lastTransactionsAt,
}: PulseFixture): PulseReadingProps => {
  const latest = samples[samples.length - 1];
  return {
    latestReadingAt: latest ? latest.takenAt : null,
    throughput: pulseThroughput(samples),
    measuredSeconds: pulseMeasuredSeconds(samples),
    praos: praosCeiling({
      maxBlockBodySize: MUSASHI_BLOCK_BODY_LIMIT,
      slotLength: MUSASHI_SLOT_SECONDS,
      activeSlotCoefficient: MUSASHI_ACTIVE_SLOT_COEFFICIENT,
    }),
    blockBodyLimit: MUSASHI_BLOCK_BODY_LIMIT,
    blockBodyLimitSource: 'genesis',
    timeline: pulseTimeline(samples, MUSASHI_BLOCK_BODY_LIMIT),
    figures: pulseFigures(samples),
    readingsSince: pulseReadingsSince(samples),
    lastTransactionsAt,
    hasThroughputMetrics: hasThroughputMetrics(samples),
    hasBlockMetrics: hasBlockMetrics(samples),
    isCatchingUp: isPulseCatchingUp(samples),
    propagation: pulsePropagation(samples),
  };
};
