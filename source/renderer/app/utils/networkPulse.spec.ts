import {
  CATCH_UP_MIN_BLOCKS,
  MAX_READING_GAP_MS,
  PULSE_STROKE_FLOOR,
  activeSlotCoefficientFrom,
  blockBodyLimitFrom,
  addPulseSample,
  endorserStrokeShare,
  hasBlockMetrics,
  hasThroughputMetrics,
  isPulseCatchingUp,
  praosCeiling,
  propagationLevel,
  pulseFigures,
  pulseIntervals,
  pulseLastTransactionsAt,
  pulseMeasuredSeconds,
  pulsePropagation,
  pulseReadingsSince,
  pulseThroughput,
  pulseTimeline,
  rankingStrokeShare,
  throughputComparison,
} from './networkPulse';
import type { PulseSample } from './networkPulse';
import type { NodeMetricValues } from '../../../common/types/node-metrics.types';
import {
  BUSY_READING_END,
  busyPulse,
  firstMinutePulse,
  quietPulse,
} from './__fixtures__/networkPulseSamples';

const START = 1797772554;

const sample = (
  seconds: number,
  metrics: NodeMetricValues = {}
): PulseSample => ({
  takenAt: 1_000_000 + seconds * 1000,
  metrics: { node_start_time: START, ...metrics },
});

// A node adding `txsPerBlock` transactions of 500 bytes each in a block every
// 20 seconds, read every 2 seconds.
const steadyNode = (
  readings: number,
  { txsPerBlock = 10, firstBlock = 100 } = {}
): Array<PulseSample> =>
  Array.from({ length: readings }, (_, index) => {
    const seconds = index * 2;
    const blocks = Math.floor(seconds / 20);
    return sample(seconds, {
      blockNum: firstBlock + blocks,
      cumulativeTxs: 5000 + blocks * txsPerBlock,
      cumulativeTxBytes: 2_500_000 + blocks * txsPerBlock * 500,
      blockfetchclient_blocksize: 6000,
    });
  });

describe('addPulseSample', () => {
  it('keeps readings within the window of the newest one', () => {
    const samples = [sample(0), sample(100), sample(200)];
    expect(
      addPulseSample(samples, sample(350), 200 * 1000).map(
        ({ takenAt }) => takenAt
      )
    ).toEqual([sample(200).takenAt, sample(350).takenAt]);
  });

  it('drops a reading taken at the same time as the last one', () => {
    const samples = [sample(0), sample(2)];
    expect(addPulseSample(samples, sample(2))).toBe(samples);
  });

  it('starts the window again from a reading taken before the last one, as when the clock steps back', () => {
    const samples = [sample(0), sample(2), sample(4)];
    expect(addPulseSample(samples, sample(1))).toEqual([sample(1)]);
    expect(
      addPulseSample(addPulseSample(samples, sample(1)), sample(3))
    ).toEqual([sample(1), sample(3)]);
  });
});

describe('pulseIntervals', () => {
  it('joins readings of one running node', () => {
    const [interval] = pulseIntervals([
      sample(0, { cumulativeTxs: 10, blockNum: 5 }),
      sample(2, { cumulativeTxs: 12, blockNum: 6 }),
    ]);
    expect(interval).toMatchObject({
      seconds: 2,
      isContinuous: true,
      isCatchingUp: false,
    });
  });

  it('does not join readings across a node restart', () => {
    const [interval] = pulseIntervals([
      sample(0, { cumulativeTxs: 10 }),
      {
        ...sample(2, { cumulativeTxs: 15 }),
        metrics: { node_start_time: START + 60, cumulativeTxs: 15 },
      },
    ]);
    expect(interval.isContinuous).toBe(false);
  });

  it('does not join readings across a counter that went down', () => {
    const [interval] = pulseIntervals([
      { takenAt: 0, metrics: { cumulativeTxBytes: 9000 } },
      { takenAt: 2000, metrics: { cumulativeTxBytes: 100 } },
    ]);
    expect(interval.isContinuous).toBe(false);
  });

  it('does not join readings further apart than the gap limit', () => {
    const [interval] = pulseIntervals([
      { takenAt: 0, metrics: {} },
      { takenAt: MAX_READING_GAP_MS + 1, metrics: {} },
    ]);
    expect(interval.isContinuous).toBe(false);
  });

  it('marks an interval in which the node added blocks faster than one a second as catching up', () => {
    const [fast, slow] = pulseIntervals([
      sample(0, { blockNum: 100 }),
      sample(2, { blockNum: 100 + CATCH_UP_MIN_BLOCKS + 1 }),
      sample(4, { blockNum: 100 + CATCH_UP_MIN_BLOCKS + 3 }),
    ]);
    expect(fast.isCatchingUp).toBe(true);
    expect(slow.isCatchingUp).toBe(false);
  });

  it('marks an interval in which transactions were applied without a block number as catching up', () => {
    const [replaying, first, live] = pulseIntervals([
      sample(0, { cumulativeTxs: 1000 }),
      sample(2, { cumulativeTxs: 61000 }),
      sample(4, { cumulativeTxs: 90000, blockNum: 19025 }),
      sample(6, { cumulativeTxs: 90010, blockNum: 19026 }),
    ]);
    expect(replaying.isCatchingUp).toBe(true);
    expect(first.isCatchingUp).toBe(true);
    expect(live.isCatchingUp).toBe(false);
  });

  it('does not take a node that has applied nothing and has no block number yet for one catching up', () => {
    const [interval] = pulseIntervals([
      sample(0, { cumulativeTxs: 1000 }),
      sample(2, { cumulativeTxs: 1000 }),
    ]);
    expect(interval.isCatchingUp).toBe(false);
  });

  it('marks an interval in which the node added old blocks as catching up, however few', () => {
    const at = (seconds: number, blockNum: number, tipAgeSeconds: number) => ({
      ...sample(seconds, { blockNum }),
      tipAgeSeconds,
    });
    const intervals = pulseIntervals([
      at(0, 100, 5000),
      at(2, 102, 4960), // two old blocks
      at(4, 105, 3), // the last of them, up to a recent one
      at(6, 106, 1), // a new block
      at(130, 106, 125), // no block for two minutes
      at(132, 107, 1), // and then one
    ]);
    expect(intervals.map(({ isCatchingUp }) => isCatchingUp)).toEqual([
      true,
      true,
      false,
      false,
      false,
    ]);
  });

  it('lets the block number go down in a rollback without breaking the interval', () => {
    const [interval] = pulseIntervals([
      sample(0, { blockNum: 100, cumulativeTxs: 50 }),
      sample(2, { blockNum: 99, cumulativeTxs: 55 }),
    ]);
    expect(interval.isContinuous).toBe(true);
  });
});

describe('pulseThroughput', () => {
  it('measures transactions and bytes per second from the counters', () => {
    // Six blocks of 10 transactions, 5,000 bytes each, over 118 seconds.
    expect(pulseThroughput(steadyNode(60))).toEqual({
      transactionsPerSecond: 50 / 118,
      bytesPerSecond: 25000 / 118,
      seconds: 118,
      transactions: 50,
      bytes: 25000,
    });
  });

  it('gives nothing until the readings cover 30 seconds', () => {
    expect(pulseThroughput(steadyNode(15))).toBeNull();
    expect(pulseThroughput(steadyNode(16))).not.toBeNull();
  });

  it('leaves out the interval across a node restart and counts from the new counters after it', () => {
    const before = steadyNode(20);
    // The restarted node counts from zero.
    const after = Array.from({ length: 20 }, (_, index) => {
      const seconds = 40 + index * 2;
      return {
        takenAt: 1_000_000 + seconds * 1000,
        metrics: {
          node_start_time: START + 40,
          blockNum: 102 + Math.floor(index / 10),
          cumulativeTxs: Math.floor(index / 10) * 4,
          cumulativeTxBytes: Math.floor(index / 10) * 2000,
        },
      };
    });
    const throughput = pulseThroughput([...before, ...after]);
    // 19 intervals before and 19 after, the one across the restart left out.
    expect(throughput?.seconds).toBe(76);
    // 10 transactions before the restart and 4 after it.
    expect(throughput?.transactionsPerSecond).toBeCloseTo(14 / 76);
    expect(throughput?.bytesPerSecond).toBeCloseTo((5000 + 2000) / 76);
  });

  it('leaves out an interval whose counters went down without a known restart', () => {
    const samples = steadyNode(30).map((reading, index) =>
      index < 15
        ? reading
        : {
            ...reading,
            metrics: {
              ...reading.metrics,
              node_start_time: undefined,
              cumulativeTxs: (reading.metrics.cumulativeTxs ?? 0) - 5000,
              cumulativeTxBytes:
                (reading.metrics.cumulativeTxBytes ?? 0) - 2_500_000,
            },
          }
    );
    expect(pulseThroughput(samples)?.seconds).toBe(56);
  });

  it('leaves out the time the node spent catching up', () => {
    const samples = steadyNode(40);
    // The node replays 500 blocks and their transactions in one interval.
    const replayed = samples.map((reading, index) =>
      index < 20
        ? reading
        : {
            ...reading,
            metrics: {
              ...reading.metrics,
              blockNum: (reading.metrics.blockNum ?? 0) + 500,
              cumulativeTxs: (reading.metrics.cumulativeTxs ?? 0) + 20000,
              cumulativeTxBytes:
                (reading.metrics.cumulativeTxBytes ?? 0) + 9_000_000,
            },
          }
    );
    const throughput = pulseThroughput(replayed);
    expect(throughput?.seconds).toBe(76);
    // The blocks at 20 and 60 seconds; the one at 40 seconds shares the
    // interval of the replay and is left out with it.
    expect(throughput?.transactionsPerSecond).toBeCloseTo(20 / 76);
  });

  it('leaves out the stored blocks a node applies again when it starts', () => {
    // The node reports no block number until they are applied. No transaction
    // follows.
    const samples = Array.from({ length: 60 }, (_, index) =>
      index < 15
        ? sample(index * 2, {
            cumulativeTxs: index * 62594,
            cumulativeTxBytes: index * 81_370_632,
          })
        : sample(index * 2, {
            cumulativeTxs: 938917,
            cumulativeTxBytes: 1_220_559_477,
            blockNum: 19025 + Math.floor(index / 15),
          })
    );
    const throughput = pulseThroughput(samples);
    expect(throughput?.transactions).toBe(0);
    expect(throughput?.bytesPerSecond).toBe(0);
  });

  it('gives nothing when the node serves no transaction counters', () => {
    expect(
      pulseThroughput(
        Array.from({ length: 30 }, (_, index) => sample(index * 2))
      )
    ).toBeNull();
  });
});

describe('isPulseCatchingUp', () => {
  it('reports a node whose newest interval was catching up', () => {
    expect(
      isPulseCatchingUp([
        sample(0, { blockNum: 1 }),
        sample(2, { blockNum: 900 }),
      ])
    ).toBe(true);
    expect(isPulseCatchingUp(steadyNode(10))).toBe(false);
    expect(isPulseCatchingUp([])).toBe(false);
  });
});

describe('hasThroughputMetrics', () => {
  it('tells whether any reading carries both cumulative counters', () => {
    expect(hasThroughputMetrics(steadyNode(3))).toBe(true);
    expect(
      hasThroughputMetrics([
        sample(0, { blockNum: 100, cumulativeTxs: 5000 }),
        sample(2, { blockNum: 100, cumulativeTxBytes: 2_500_000 }),
      ])
    ).toBe(false);
    expect(hasThroughputMetrics([sample(0, { blockNum: 100 })])).toBe(false);
    expect(hasThroughputMetrics([])).toBe(false);
  });
});

describe('hasBlockMetrics', () => {
  it('tells whether any reading carries the block number', () => {
    expect(hasBlockMetrics(steadyNode(3))).toBe(true);
    expect(
      hasBlockMetrics([
        sample(0, { cumulativeTxs: 5000, cumulativeTxBytes: 1 }),
      ])
    ).toBe(false);
    expect(hasBlockMetrics([])).toBe(false);
  });
});

describe('praosCeiling', () => {
  it('carries one largest block body per average block interval', () => {
    // Musashi: 90,112-byte bodies, 1-second slots, active slot coefficient 0.05.
    expect(
      praosCeiling({
        maxBlockBodySize: 90112,
        slotLength: 1,
        activeSlotCoefficient: 0.05,
      })
    ).toEqual({
      maxBlockBodySize: 90112,
      blockIntervalSeconds: 20,
      bytesPerSecond: 4505.6,
    });
  });

  it('gives nothing without every parameter', () => {
    const known = {
      maxBlockBodySize: 90112,
      slotLength: 1,
      activeSlotCoefficient: 0.05,
    };
    expect(praosCeiling({ ...known, maxBlockBodySize: null })).toBeNull();
    expect(praosCeiling({ ...known, slotLength: undefined })).toBeNull();
    expect(praosCeiling({ ...known, activeSlotCoefficient: 0 })).toBeNull();
    expect(praosCeiling({ ...known, activeSlotCoefficient: 5 })).toBeNull();
    expect(praosCeiling({ ...known, slotLength: NaN })).toBeNull();
  });
});

describe('activeSlotCoefficientFrom', () => {
  it('reads the percentage the wallet reports', () => {
    expect(activeSlotCoefficientFrom({ quantity: 5, unit: 'percent' })).toBe(
      0.05
    );
    expect(
      activeSlotCoefficientFrom({ quantity: 5, unit: 'ratio' })
    ).toBeNull();
    expect(
      activeSlotCoefficientFrom({ quantity: 0, unit: 'percent' })
    ).toBeNull();
    expect(activeSlotCoefficientFrom(null)).toBeNull();
  });
});

describe('blockBodyLimitFrom', () => {
  it('takes the wallet quantity and names the wallet as the source', () => {
    expect(
      blockBodyLimitFrom({ quantity: 1048576, unit: 'byte' }, 90112)
    ).toEqual({ limit: 1048576, source: 'wallet' });
  });

  it('keeps the fallback from genesis when the wallet reports nothing usable', () => {
    const genesis = { limit: 90112, source: 'genesis' };
    expect(blockBodyLimitFrom(undefined, 90112)).toEqual(genesis);
    expect(blockBodyLimitFrom(null, 90112)).toEqual(genesis);
    expect(blockBodyLimitFrom({ quantity: 0, unit: 'byte' }, 90112)).toEqual(
      genesis
    );
    expect(blockBodyLimitFrom({ quantity: -5, unit: 'byte' }, 90112)).toEqual(
      genesis
    );
    expect(blockBodyLimitFrom(undefined, null)).toEqual({
      limit: null,
      source: 'genesis',
    });
  });

  it('keeps the fallback when the quantity is not a finite integer', () => {
    const limit = (quantity: number) =>
      blockBodyLimitFrom({ quantity, unit: 'byte' }, 90112);
    const genesis = { limit: 90112, source: 'genesis' };
    expect(limit(Number.NaN)).toEqual(genesis);
    expect(limit(Number.POSITIVE_INFINITY)).toEqual(genesis);
    expect(limit(1024.5)).toEqual(genesis);
  });

  it('keeps the fallback when the unit is not byte', () => {
    const genesis = { limit: 90112, source: 'genesis' };
    expect(
      blockBodyLimitFrom({ quantity: 1048576, unit: 'kilobyte' }, 90112)
    ).toEqual(genesis);
    expect(blockBodyLimitFrom({ quantity: 1048576 }, 90112)).toEqual(genesis);
  });
});

describe('pulsePropagation', () => {
  it('reads the shares of recent blocks and the latest delay from the newest reading', () => {
    expect(
      pulsePropagation([
        sample(0, { blockfetchclient_blockdelay_cdfOne: 0.5 }),
        sample(2, {
          blockfetchclient_blockdelay: 0.693,
          blockfetchclient_blockdelay_cdfOne: 0.9213,
          blockfetchclient_blockdelay_cdfThree: 0.9981,
          blockfetchclient_blockdelay_cdfFive: 1.0000001,
        }),
      ])
    ).toEqual({
      withinOneSecond: 0.9213,
      withinThreeSeconds: 0.9981,
      withinFiveSeconds: 1,
      latestDelaySeconds: 0.693,
    });
  });

  it('gives the shares as missing until the node reports them', () => {
    expect(
      pulsePropagation([sample(0, { blockfetchclient_blockdelay: 1.2 })])
    ).toEqual({
      withinOneSecond: null,
      withinThreeSeconds: null,
      withinFiveSeconds: null,
      latestDelaySeconds: 1.2,
    });
  });

  it('gives nothing when the node reports no propagation metrics', () => {
    expect(pulsePropagation(steadyNode(2))).toBeNull();
    expect(pulsePropagation([])).toBeNull();
  });
});

// Two readings either side of a block's arrival, with the counters' rise
// across them.
const arrival = (
  added: number,
  {
    size = 974 as number | null,
    txs = 1922 as number | null,
    txBytes = 2591057 as number | null,
    delay = 0.55,
  } = {}
): Array<PulseSample> => [
  sample(0, {
    blockNum: 15000,
    cumulativeTxs: 1_000_000,
    cumulativeTxBytes: 1_500_000_000,
  }),
  sample(2, {
    blockNum: 15000 + added,
    blockfetchclient_blocksize: size,
    blockfetchclient_blockdelay: delay,
    cumulativeTxs: txs == null ? undefined : 1_000_000 + txs,
    cumulativeTxBytes: txBytes == null ? undefined : 1_500_000_000 + txBytes,
  }),
];

describe('pulseTimeline', () => {
  it.each([
    ['empty', { size: 865, txs: 0, txBytes: 0 }, 'empty'],
    [
      'with its own transactions',
      { size: 84134, txs: 64, txBytes: 83200 },
      'own',
    ],
    ['certifying', { size: 974, txs: 1922, txBytes: 2591057 }, 'certifying'],
    [
      'certifying a small endorser block',
      { size: 974, txs: 19, txBytes: 24700 },
      'certifying',
    ],
    [
      'with its own transactions filling it',
      { size: 90112, txs: 70, txBytes: 90112 },
      'own',
    ],
  ])('reads a block %s from the counters against its size', (_, rise, kind) => {
    const [block] = pulseTimeline(arrival(1, rise), 90112).blocks;
    expect(block.kind).toBe(kind);
  });

  it('places each new block at the reading that first showed it, with its size, delay and what it applied', () => {
    const { blocks } = pulseTimeline(
      arrival(1, { size: 84134, txs: 64, txBytes: 83200 }),
      90112
    );
    expect(blocks).toEqual([
      {
        at: sample(2).takenAt,
        blockNum: 15001,
        bytes: 84134,
        kind: 'own',
        lag: 0,
        together: null,
        transactions: 64,
        transactionBytes: 83200,
        delaySeconds: 0.55,
      },
    ]);
  });

  it('hangs an endorser stroke from each certifying block, with what was applied with it', () => {
    expect(pulseTimeline(arrival(1), 90112).certificates).toEqual([
      {
        at: sample(2).takenAt,
        blockNum: 15001,
        transactions: 1922,
        bytes: 2591057,
        together: null,
      },
    ]);
  });

  it('gives blocks that arrived in one reading no kind of their own, and the latest alone a size', () => {
    const { blocks } = pulseTimeline(
      arrival(2, { size: 84134, txs: 2000, txBytes: 2675224 }),
      90112
    );
    expect(
      blocks.map(({ blockNum, kind, lag, bytes, together, delaySeconds }) => ({
        blockNum,
        kind,
        lag,
        bytes,
        together,
        delaySeconds,
      }))
    ).toEqual([
      {
        blockNum: 15001,
        kind: 'unknown',
        lag: 1,
        bytes: null,
        together: { first: 15001, last: 15002 },
        delaySeconds: null,
      },
      {
        blockNum: 15002,
        kind: 'unknown',
        lag: 0,
        bytes: 84134,
        together: { first: 15001, last: 15002 },
        delaySeconds: 0.55,
      },
    ]);
  });

  it('hangs one certificate at the last of blocks that arrived together when more was applied than they could hold', () => {
    const together = arrival(2, { size: 84134, txs: 2000, txBytes: 2675224 });
    expect(pulseTimeline(together, 90112).certificates).toEqual([
      {
        at: sample(2).takenAt,
        blockNum: 15002,
        transactions: 2000,
        bytes: 2675224,
        together: { first: 15001, last: 15002 },
      },
    ]);
    const couldHold = arrival(2, { size: 84134, txs: 120, txBytes: 170000 });
    expect(pulseTimeline(couldHold, 90112).certificates).toEqual([]);
    expect(pulseTimeline(together, null).certificates).toEqual([]);
  });

  it('gives a block whose size or counters are missing no kind, and no certificate', () => {
    for (const missing of [{ size: null }, { txs: null }, { txBytes: null }]) {
      const timeline = pulseTimeline(arrival(1, missing), 90112);
      expect(timeline.blocks.map(({ kind }) => kind)).toEqual(['unknown']);
      expect(timeline.certificates).toEqual([]);
    }
  });

  it('places no blocks while the node catches up, across a restart or in a rollback', () => {
    expect(
      pulseTimeline(
        [sample(0, { blockNum: 1 }), sample(2, { blockNum: 900 })],
        90112
      ).blocks
    ).toEqual([]);
    expect(
      pulseTimeline(
        [
          sample(0, { blockNum: 100 }),
          {
            takenAt: sample(2).takenAt,
            metrics: { node_start_time: START + 9, blockNum: 101 },
          },
        ],
        90112
      ).blocks
    ).toEqual([]);
    expect(
      pulseTimeline(
        [sample(0, { blockNum: 100 }), sample(2, { blockNum: 99 })],
        90112
      ).blocks
    ).toEqual([]);
  });

  it('reads the busy Musashi window as 16 blocks, one every 19 s, 7 with their own transactions and 9 certifying', () => {
    const { blocks, certificates, meanGapMs } = pulseTimeline(
      busyPulse().samples,
      90112
    );
    const count = (kind: string) =>
      blocks.filter((block) => block.kind === kind).length;
    expect(blocks).toHaveLength(16);
    expect(count('own')).toBe(7);
    expect(count('certifying')).toBe(9);
    expect(certificates).toHaveLength(9);
    expect(Math.round((meanGapMs || 0) / 1000)).toBe(19);
  });

  it('reads the busy window with blocks 15,706 and 15,707 in one reading as one certificate of 2,000 transactions', () => {
    const { blocks, certificates } = pulseTimeline(
      busyPulse({ together: true }).samples,
      90112
    );
    expect(
      blocks
        .filter(({ together }) => together != null)
        .map(({ blockNum }) => blockNum)
    ).toEqual([15706, 15707]);
    expect(
      certificates.filter(({ together }) => together != null)
    ).toMatchObject([{ blockNum: 15707, transactions: 2000, bytes: 2675224 }]);
  });

  it('reads the quiet window as empty blocks only', () => {
    const { blocks, certificates } = pulseTimeline(
      quietPulse(BUSY_READING_END).samples,
      90112
    );
    expect(blocks.length).toBeGreaterThan(10);
    expect(blocks.every(({ kind }) => kind === 'empty')).toBe(true);
    expect(certificates).toEqual([]);
  });

  it('keeps only the later block when a rollback brings a block number back, with its certificate if it has one', () => {
    const reading = (seconds: number, blockNum: number, txs: number) =>
      sample(seconds, {
        blockNum,
        blockfetchclient_blocksize: 974,
        cumulativeTxs: 1_000_000 + txs,
        cumulativeTxBytes: 1_500_000_000 + txs * 1300,
      });
    const { blocks, certificates } = pulseTimeline(
      [
        reading(0, 100, 0),
        reading(2, 101, 1900),
        reading(4, 100, 1900),
        reading(6, 101, 1900),
      ],
      90112
    );
    expect(blocks.map(({ blockNum, at }) => [blockNum, at])).toEqual([
      [101, sample(6).takenAt],
    ]);
    expect(blocks[0].kind).toBe('empty');
    expect(certificates).toEqual([]);
  });
});

describe('rankingStrokeShare', () => {
  it('stands every block a third of the way up and the rest by the square root of its size', () => {
    expect(rankingStrokeShare(0, 90112)).toBeCloseTo(PULSE_STROKE_FLOOR);
    expect(rankingStrokeShare(90112, 90112)).toBeCloseTo(1);
    expect(rankingStrokeShare(90112 / 4, 90112)).toBeCloseTo(
      PULSE_STROKE_FLOOR + (1 - PULSE_STROKE_FLOOR) / 2
    );
  });

  it('stops at the limit, and stands a block of unknown size at half', () => {
    expect(rankingStrokeShare(200000, 90112)).toBeCloseTo(1);
    expect(rankingStrokeShare(null, 90112)).toBe(0.5);
    expect(rankingStrokeShare(4000, null)).toBe(0.5);
  });
});

describe('endorserStrokeShare', () => {
  it('measures against the largest in view', () => {
    expect(endorserStrokeShare(2675224, 2675224)).toBeCloseTo(1);
    expect(endorserStrokeShare(2675224 / 4, 2675224)).toBeCloseTo(
      PULSE_STROKE_FLOOR + (1 - PULSE_STROKE_FLOOR) / 2
    );
  });
});

describe('pulseFigures', () => {
  it('reads the figures of the newest reading', () => {
    expect(pulseFigures(busyPulse().samples)).toEqual({
      blockNum: 15714,
      epoch: 15,
      slotInEpoch: 10850,
      nodeStartedAt: BUSY_READING_END - (2 * 3600 + 14 * 60) * 1000,
      totalTransactions: 1387449,
      totalTransactionBytes: 1833801141,
      mempoolTransactions: 3522,
      volatileEndorserBlocks: 105,
      immutableEndorserBlocks: 3296,
      endorserDataFetched: 1630374783,
    });
  });

  it('gives a figure the node does not serve as missing', () => {
    const figures = pulseFigures([sample(0, { blockNum: 5 })]);
    expect(figures.mempoolTransactions).toBeNull();
    expect(figures.endorserDataFetched).toBeNull();
    expect(pulseFigures([]).blockNum).toBeNull();
  });
});

describe('pulseThroughput on the busy reading', () => {
  it('measures 53.1 transactions and 70.8 kB per second', () => {
    const throughput = pulseThroughput(busyPulse().samples);
    expect(throughput?.transactionsPerSecond.toFixed(1)).toBe('53.1');
    expect(((throughput?.bytesPerSecond || 0) / 1000).toFixed(1)).toBe('70.8');
  });
});

describe('pulseMeasuredSeconds', () => {
  it('counts the seconds of usable readings so far', () => {
    expect(
      pulseMeasuredSeconds(firstMinutePulse(BUSY_READING_END).samples)
    ).toBe(24);
    expect(pulseMeasuredSeconds(busyPulse().samples)).toBe(300);
  });
});

describe('pulseReadingsSince', () => {
  it('gives when the readings began while they cover less than the window', () => {
    const { samples } = firstMinutePulse(BUSY_READING_END);
    expect(pulseReadingsSince(samples)).toBe(samples[0].takenAt);
    expect(pulseReadingsSince(busyPulse().samples)).toBeNull();
    expect(pulseReadingsSince([])).toBeNull();
  });
});

describe('pulseLastTransactionsAt', () => {
  it('moves to a reading across which the transaction counter rose', () => {
    const [from, to] = arrival(1);
    expect(pulseLastTransactionsAt(null, from, to)).toBe(to.takenAt);
  });

  it('keeps the previous time when the counter did not rise, across a restart, or without a previous reading', () => {
    const [from, to] = arrival(1, { txs: 0, txBytes: 0 });
    expect(pulseLastTransactionsAt(7, from, to)).toBe(7);
    const restarted = {
      ...arrival(1)[1],
      metrics: { ...arrival(1)[1].metrics, node_start_time: START + 9 },
    };
    expect(pulseLastTransactionsAt(7, from, restarted)).toBe(7);
    expect(pulseLastTransactionsAt(7, undefined, to)).toBe(7);
  });

  it('drops a time later than a reading taken after the clock stepped back', () => {
    const [from, to] = arrival(1);
    const earlier = { ...to, takenAt: from.takenAt - 5000 };
    expect(pulseLastTransactionsAt(from.takenAt, from, earlier)).toBeNull();
    expect(pulseLastTransactionsAt(earlier.takenAt - 1, from, earlier)).toBe(
      earlier.takenAt - 1
    );
    expect(pulseLastTransactionsAt(null, from, earlier)).toBeNull();
  });
});

describe('propagationLevel', () => {
  it('judges the 5 s share against the 95 % line and the 90 % step', () => {
    expect(propagationLevel(1)).toBe('on');
    expect(propagationLevel(0.95)).toBe('on');
    expect(propagationLevel(0.9316)).toBe('below');
    expect(propagationLevel(0.9)).toBe('below');
    expect(propagationLevel(0.8417)).toBe('well');
    expect(propagationLevel(null)).toBeNull();
  });
});

describe('throughputComparison', () => {
  it('scales the bar past the larger rate and names the ratio once clearly above Praos', () => {
    expect(throughputComparison(70830, 4505.6)).toEqual({
      scale: 70830 * 1.15,
      timesPraos: 70830 / 4505.6,
    });
    expect(throughputComparison(4600, 4505.6).timesPraos).toBeNull();
    expect(throughputComparison(0, 4505.6).scale).toBeCloseTo(4505.6 * 1.15);
    expect(throughputComparison(null, null)).toEqual({
      scale: 1,
      timesPraos: null,
    });
  });
});
