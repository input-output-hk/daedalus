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

// `reading`: the node answered the last read, or none has come back yet.
// `not-configured`: the build names no metrics port. `unreachable`: the node
// did not answer the last read.
export type NetworkPulseStatus = 'reading' | 'not-configured' | 'unreachable';

// A Dojo build's network pulse: readings of the local node's metrics, taken
// from when the application starts until it quits, so the page shows the
// last window as soon as it opens.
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
    // A read still waiting on a slow node is not overtaken by the next one.
    if (this._isReading) return;
    this._isReading = true;
    try {
      const reading = await nodeMetricsChannel.request();
      runInAction('apply a node metrics reading', () => {
        if (!this._pollTimer) return;
        if (reading.status === 'ok') {
          this.status = 'reading';
          this.maxBlockBodySize = reading.maxBlockBodySize;
          const sample = {
            takenAt: reading.takenAt,
            metrics: reading.metrics,
            tipAgeSeconds: reading.tipAgeSeconds,
          };
          const previous = this.samples[this.samples.length - 1];
          const samples = addPulseSample(this.samples, sample);
          if (samples !== this.samples) {
            this.lastTransactionsAt = pulseLastTransactionsAt(
              this.lastTransactionsAt,
              previous,
              sample
            );
            this.samples = samples;
          }
        } else {
          this.status = reading.reason;
        }
      });
    } catch {
      runInAction('record a failed node metrics reading', () => {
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
