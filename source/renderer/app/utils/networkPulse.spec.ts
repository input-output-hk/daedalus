import {
  CATCH_UP_MIN_BLOCKS,
  MAX_READING_GAP_MS,
  activeSlotCoefficientFrom,
  blockBodyLimitFrom,
  addPulseSample,
  hasBlockMetrics,
  hasLeiosMetrics,
  hasThroughputMetrics,
  isPulseCatchingUp,
  praosCeiling,
  pulseBlocks,
  pulseEndorsements,
  pulseIntervals,
  pulsePropagation,
  pulseThroughput,
} from './networkPulse';
import type { PulseSample } from './networkPulse';
import type { NodeMetricValues } from '../../../common/types/node-metrics.types';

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

  it('drops a reading no newer than the last one', () => {
    const samples = [sample(0), sample(2)];
    expect(addPulseSample(samples, sample(2))).toBe(samples);
    expect(addPulseSample(samples, sample(1))).toBe(samples);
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

describe('pulseBlocks', () => {
  it('marks each new block at the reading that first showed it, with its size', () => {
    expect(
      pulseBlocks([
        sample(0, { blockNum: 100, blockfetchclient_blocksize: 4000 }),
        sample(2, { blockNum: 100, blockfetchclient_blocksize: 4000 }),
        sample(4, { blockNum: 101, blockfetchclient_blocksize: 26302 }),
      ])
    ).toEqual([{ at: sample(4).takenAt, blockNum: 101, bytes: 26302 }]);
  });

  it('gives the latest block alone a size when several arrive between readings', () => {
    expect(
      pulseBlocks([
        sample(0, { blockNum: 100 }),
        sample(2, { blockNum: 102, blockfetchclient_blocksize: 9000 }),
      ])
    ).toEqual([
      { at: sample(2).takenAt, blockNum: 101, bytes: null },
      { at: sample(2).takenAt, blockNum: 102, bytes: 9000 },
    ]);
  });

  it('marks no blocks while the node catches up, across a restart or in a rollback', () => {
    expect(
      pulseBlocks([sample(0, { blockNum: 1 }), sample(2, { blockNum: 900 })])
    ).toEqual([]);
    expect(
      pulseBlocks([
        sample(0, { blockNum: 100 }),
        {
          takenAt: sample(2).takenAt,
          metrics: { node_start_time: START + 9, blockNum: 101 },
        },
      ])
    ).toEqual([]);
    expect(
      pulseBlocks([sample(0, { blockNum: 100 }), sample(2, { blockNum: 99 })])
    ).toEqual([]);
  });

  it('gives a block without a reported size no size', () => {
    expect(
      pulseBlocks([sample(0, { blockNum: 7 }), sample(2, { blockNum: 8 })])
    ).toEqual([{ at: sample(2).takenAt, blockNum: 8, bytes: null }]);
  });
});

describe('pulseEndorsements', () => {
  it('marks the intervals in which the node fetched endorser block data', () => {
    expect(
      pulseEndorsements([
        sample(0, {
          leiosFetchBodyGoodBytes: 1000,
          leiosFetchTxsGoodBytes: 50000,
        }),
        sample(2, {
          leiosFetchBodyGoodBytes: 1000,
          leiosFetchTxsGoodBytes: 50000,
        }),
        sample(4, {
          leiosFetchBodyGoodBytes: 1400,
          leiosFetchTxsGoodBytes: 290000,
        }),
      ])
    ).toEqual([
      { from: sample(2).takenAt, to: sample(4).takenAt, bytes: 240400 },
    ]);
  });

  it('reads one counter when the node serves only that one', () => {
    expect(
      pulseEndorsements([
        sample(0, { leiosFetchTxsGoodBytes: 10 }),
        sample(2, { leiosFetchTxsGoodBytes: 70 }),
      ])
    ).toEqual([{ from: sample(0).takenAt, to: sample(2).takenAt, bytes: 60 }]);
  });

  it('marks nothing without Leios metrics or across a restart', () => {
    expect(pulseEndorsements(steadyNode(10))).toEqual([]);
    expect(
      pulseEndorsements([
        sample(0, { leiosFetchTxsGoodBytes: 10 }),
        {
          takenAt: sample(2).takenAt,
          metrics: { node_start_time: START + 2, leiosFetchTxsGoodBytes: 900 },
        },
      ])
    ).toEqual([]);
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

describe('hasLeiosMetrics', () => {
  it('tells whether any reading carries a Leios fetch counter', () => {
    expect(hasLeiosMetrics(steadyNode(3))).toBe(false);
    expect(
      hasLeiosMetrics([sample(0), sample(2, { leiosFetchBodyGoodBytes: 0 })])
    ).toBe(true);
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
