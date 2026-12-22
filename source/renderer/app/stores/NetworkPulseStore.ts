import { computed, observable, runInAction } from 'mobx';
import Store from './lib/Store';
import { nodeMetricsChannel } from '../ipc/nodeMetricsChannel';
import {
  PULSE_POLL_MS,
  activeSlotCoefficientFrom,
  blockBodyLimitFrom,
  addPulseSample,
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
} from '../utils/networkPulse';
import type {
  BlockBodyLimitSource,
  PraosCeiling,
  PulseFigures,
  PulsePropagation,
  PulseSample,
  PulseThroughput,
  PulseTimeline,
} from '../utils/networkPulse';
import type { NodeMetricsStatus } from '../../../common/types/node-metrics.types';

export type NetworkPulseStatus = NodeMetricsStatus;

// A Dojo build's network pulse: readings of the local node's metrics, which
// the main process takes from when the application starts until it quits, so
// the page shows the last window as soon as it opens. The store asks for those
// it has not seen.
export default class NetworkPulseStore extends Store {
  @observable
  samples: Array<PulseSample> = [];
  @observable
  status: NetworkPulseStatus = 'reading';
  @observable
  maxBlockBodySize: number | null = null;
  // When the node's transaction counter last rose since the application
  // started, kept beyond the window; null until a rise is seen.
  @observable
  lastTransactionsAt: number | null = null;

  _pollTimer: ReturnType<typeof setInterval> | null = null;
  _isReading = false;

  setup() {
    super.setup();
    if (!global.isDojo) return;
    this._pollTimer = setInterval(this._read, PULSE_POLL_MS);
    this._read();
  }

  teardown() {
    super.teardown();
    if (this._pollTimer) clearInterval(this._pollTimer);
    this._pollTimer = null;
  }

  _read = async (): Promise<void> => {
    // A request still waiting is not overtaken by the next one.
    if (this._isReading) return;
    this._isReading = true;
    try {
      const reply = await nodeMetricsChannel.request({
        after: this.latestReadingAt,
      });
      runInAction('apply node metrics readings', () => {
        if (!this._pollTimer) return;
        this.status = reply.status;
        const { readings } = reply;
        if (!readings.length) return;
        let previous = this.samples[this.samples.length - 1];
        let samples = reply.continues ? this.samples : [];
        let { lastTransactionsAt } = this;
        for (const { maxBlockBodySize, ...sample } of readings) {
          const added = addPulseSample(samples, sample);
          if (added !== samples) {
            lastTransactionsAt = pulseLastTransactionsAt(
              lastTransactionsAt,
              previous,
              sample
            );
            samples = added;
            previous = sample;
          }
          this.maxBlockBodySize = maxBlockBodySize;
        }
        this.samples = samples;
        this.lastTransactionsAt = lastTransactionsAt;
      });
    } catch {
      runInAction('record a failed node metrics request', () => {
        if (this._pollTimer) this.status = 'unreachable';
      });
    } finally {
      this._isReading = false;
    }
  };

  @computed
  get throughput(): PulseThroughput | null {
    return pulseThroughput(this.samples);
  }

  // The seconds of readings throughput is measured over so far.
  @computed
  get measuredSeconds(): number {
    return pulseMeasuredSeconds(this.samples);
  }

  // The blocks in the window, what each applied, and the endorser blocks
  // they certified.
  @computed
  get timeline(): PulseTimeline {
    return pulseTimeline(this.samples, this.blockBodyLimit);
  }

  // The node's figures from the newest reading.
  @computed
  get figures(): PulseFigures {
    return pulseFigures(this.samples);
  }

  // When the readings in view began, while they cover less than the window.
  @computed
  get readingsSince(): number | null {
    return pulseReadingsSince(this.samples);
  }

  @computed
  get hasThroughputMetrics(): boolean {
    return hasThroughputMetrics(this.samples);
  }

  @computed
  get hasBlockMetrics(): boolean {
    return hasBlockMetrics(this.samples);
  }

  @computed
  get isCatchingUp(): boolean {
    return isPulseCatchingUp(this.samples);
  }

  @computed
  get propagation(): PulsePropagation | null {
    return pulsePropagation(this.samples);
  }

  // The block body limit and its source: the wallet's value when it reports
  // one, otherwise the limit in the node's genesis.
  @computed
  get blockBodyLimitReading(): {
    limit: number | null;
    source: BlockBodyLimitSource;
  } {
    return blockBodyLimitFrom(
      this.stores.networkStatus.getNetworkParametersRequest.result
        ?.maximumBlockBodySize,
      this.maxBlockBodySize
    );
  }

  get blockBodyLimit(): number | null {
    return this.blockBodyLimitReading.limit;
  }

  get blockBodyLimitSource(): BlockBodyLimitSource {
    return this.blockBodyLimitReading.source;
  }

  // The Praos ceiling from the block body limit and the slot length and
  // active slot coefficient the wallet reports.
  @computed
  get praos(): PraosCeiling | null {
    const { networkStatus } = this.stores;
    return praosCeiling({
      maxBlockBodySize: this.blockBodyLimit,
      slotLength: networkStatus.slotLength,
      activeSlotCoefficient: activeSlotCoefficientFrom(
        networkStatus.getNetworkParametersRequest.result?.activeSlotCoefficient
      ),
    });
  }

  // The time of the newest reading, the right edge of the view's timeline.
  @computed
  get latestReadingAt(): number | null {
    const latest = this.samples[this.samples.length - 1];
    return latest ? latest.takenAt : null;
  }
}
