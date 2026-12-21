import { action, computed, observable, runInAction } from 'mobx';
import Store from './lib/Store';
import { nodeMetricsChannel } from '../ipc/nodeMetricsChannel';
import {
  PULSE_POLL_MS,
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
  pulsePropagation,
  pulseThroughput,
} from '../utils/networkPulse';
import type {
  BlockBodyLimitSource,
  PraosCeiling,
  PulseBlock,
  PulseEndorsement,
  PulsePropagation,
  PulseSample,
  PulseThroughput,
} from '../utils/networkPulse';

// `idle`: no page is reading. `reading`: the node answered the last read.
// `not-configured`: the build names no metrics port. `unreachable`: the node
// did not answer the last read.
export type NetworkPulseStatus =
  | 'idle'
  | 'reading'
  | 'not-configured'
  | 'unreachable';

// A Dojo build's network pulse: readings of the local node's metrics, taken
// only while a page shows them.
export default class NetworkPulseStore extends Store {
  @observable
  samples: Array<PulseSample> = [];
  @observable
  status: NetworkPulseStatus = 'idle';
  @observable
  maxBlockBodySize: number | null = null;

  _pollTimer: ReturnType<typeof setInterval> | null = null;
  _isReading = false;
  _readers = 0;

  @action
  startReading = (): void => {
    if (!global.isDojo) return;
    this._readers += 1;
    if (this._pollTimer) return;
    this.samples = [];
    this.status = 'reading';
    this._pollTimer = setInterval(this._read, PULSE_POLL_MS);
    this._read();
  };

  @action
  stopReading = (): void => {
    this._readers = Math.max(0, this._readers - 1);
    if (this._readers > 0) return;
    if (this._pollTimer) clearInterval(this._pollTimer);
    this._pollTimer = null;
    this.samples = [];
    this.status = 'idle';
  };

  teardown() {
    super.teardown();
    if (this._pollTimer) clearInterval(this._pollTimer);
    this._pollTimer = null;
    this._readers = 0;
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
          this.samples = addPulseSample(this.samples, {
            takenAt: reading.takenAt,
            metrics: reading.metrics,
          });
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

  @computed
  get blocks(): Array<PulseBlock> {
    return pulseBlocks(this.samples);
  }

  @computed
  get endorsements(): Array<PulseEndorsement> {
    return pulseEndorsements(this.samples);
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
  get hasLeiosMetrics(): boolean {
    return hasLeiosMetrics(this.samples);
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
