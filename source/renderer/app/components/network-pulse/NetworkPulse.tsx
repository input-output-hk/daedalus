import React, { Component } from 'react';
import { defineMessages, injectIntl } from 'react-intl';
import classNames from 'classnames';
import type { Intl } from '../../types/i18nTypes';
import { formattedNumber } from '../../utils/formatters';
import { PULSE_POLL_MS, PULSE_WINDOW_MS } from '../../utils/networkPulse';
import type {
  BlockBodyLimitSource,
  PraosCeiling,
  PulseFigures,
  PulsePropagation,
  PulseThroughput,
  PulseTimeline,
} from '../../utils/networkPulse';
import type { NetworkPulseStatus } from '../../stores/NetworkPulseStore';
import NetworkPulseInfo from './NetworkPulseInfo';
import NetworkPulseThroughput from './NetworkPulseThroughput';
import NetworkPulsePropagation from './NetworkPulsePropagation';
import NetworkPulseBlocks from './NetworkPulseBlocks';
import { pulseDrawing } from './networkPulseDrawing';
import { formatAgo, formatDuration } from './networkPulseFormat';
import styles from './NetworkPulse.scss';

export const messages = defineMessages({
  title: {
    id: 'networkPulse.title',
    defaultMessage: '!!!{network} network pulse',
    description:
      'Heading of the network pulse page in a Dojo build. {network} is the network name, such as "Musashi".',
  },
  titleWithoutNetwork: {
    id: 'networkPulse.titleWithoutNetwork',
    defaultMessage: '!!!Network pulse',
    description:
      'Heading of the network pulse page in a Dojo build whose network name is unknown.',
  },
  about: {
    id: 'networkPulse.about',
    defaultMessage: '!!!About this page',
    description:
      "Accessible name of the network pulse page's info button and of its popover.",
  },
  aboutNetwork: {
    id: 'networkPulse.aboutNetwork',
    defaultMessage:
      "!!!What this computer's node sees of the {network} network.",
    description:
      'First paragraph of the network pulse page popover. {network} is the network name, such as "Musashi".',
  },
  aboutWithoutNetwork: {
    id: 'networkPulse.aboutWithoutNetwork',
    defaultMessage: "!!!What this computer's node sees of the network.",
    description:
      'First paragraph of the network pulse page popover, when the network name is unknown.',
  },
  aboutReading: {
    id: 'networkPulse.aboutReading',
    defaultMessage:
      "!!!Daedalus reads the node's metrics every {interval} from the moment Daedalus starts and keeps the last {window}, so this page opens with history.",
    description:
      'Second paragraph of the network pulse page popover. The node is read in the background while the application runs, not only while the page is open. {interval} and {window} are durations such as "2 s" and "5 min".',
  },
  epoch: {
    id: 'networkPulse.epoch',
    defaultMessage: '!!!Epoch',
    description: "Label of the epoch of the node's tip.",
  },
  slotInEpoch: {
    id: 'networkPulse.slotInEpoch',
    defaultMessage: '!!!Slot in epoch',
    description: "Label of the slot of the node's tip within its epoch.",
  },
  nodeRunning: {
    id: 'networkPulse.nodeRunning',
    defaultMessage: '!!!Node running',
    description:
      'Label of how long the node has been running, such as "2 h 14 min".',
  },
  latestBlockSeal: {
    id: 'networkPulse.latestBlockSeal',
    defaultMessage: '!!!Latest block {block}',
    description:
      "Accessible name of the label that shows the number of the node's latest block.",
  },
  latestBlockAgo: {
    id: 'networkPulse.latestBlockAgo',
    defaultMessage: '!!!Latest block, {ago}',
    description:
      'Caption under the latest block\'s number: when the block arrived. {ago} is how long ago, such as "18 s ago".',
  },
  latestBlock: {
    id: 'networkPulse.latestBlock',
    defaultMessage: '!!!Latest block',
    description:
      "Caption under the latest block's number, when the block arrived before the readings in view.",
  },
  notConfigured: {
    id: 'networkPulse.notConfigured',
    defaultMessage:
      '!!!This build does not say where the node serves its metrics, so there is nothing to show.',
    description:
      'Network pulse page when the build names no metrics port for the node.',
  },
  unreachable: {
    id: 'networkPulse.unreachable',
    defaultMessage:
      '!!!The node is not answering on its metrics port. It may still be starting.',
    description:
      'Network pulse page when the node does not answer a metrics read.',
  },
  waiting: {
    id: 'networkPulse.waiting',
    defaultMessage: "!!!Reading the node's metrics.",
    description: 'Network pulse page before the first metrics reading.',
  },
  catchingUp: {
    id: 'networkPulse.catchingUp',
    defaultMessage:
      '!!!The node is catching up with the chain. Blocks and throughput show once it follows the tip.',
    description:
      'Network pulse page while the node applies blocks faster than the network makes them.',
  },
});

type Props = {
  intl: Intl;
  // The active theme, which decides how the page is drawn.
  theme: string;
  networkName: string | null | undefined;
  status: NetworkPulseStatus;
  latestReadingAt: number | null;
  throughput: PulseThroughput | null;
  // The seconds of readings throughput is measured over so far.
  measuredSeconds: number;
  praos: PraosCeiling | null;
  blockBodyLimit: number | null;
  // Where the limit came from: the wallet, or the network's genesis.
  blockBodyLimitSource: BlockBodyLimitSource;
  timeline: PulseTimeline;
  figures: PulseFigures;
  // When the readings in view began, while they cover less than the window.
  readingsSince: number | null;
  // When the node's transaction counter last rose since the application
  // started.
  lastTransactionsAt: number | null;
  // Whether any reading carries the metrics a tile is drawn from; a tile
  // whose metrics the node does not report is left out.
  hasThroughputMetrics: boolean;
  hasBlockMetrics: boolean;
  isCatchingUp: boolean;
  propagation: PulsePropagation | null;
};

type State = {
  // The clock relative times are read against, ticking every second.
  now: number;
  blockNum: number | null;
  // A new block arrived since the page opened.
  isSealPressed: boolean;
};

const TICK_MS = 1000;

// A Dojo build's network pulse: what this computer's node sees of the
// network, from readings of its metrics kept while the application runs.
class NetworkPulse extends Component<Props, State> {
  state: State = {
    now: Date.now(),
    blockNum: null,
    isSealPressed: false,
  };

  _ticker: ReturnType<typeof setInterval> | null = null;

  static getDerivedStateFromProps(props: Props, state: State) {
    const { blockNum } = props.figures;
    if (blockNum === state.blockNum) return null;
    return {
      blockNum,
      isSealPressed: state.blockNum != null && blockNum != null,
    };
  }

  componentDidMount() {
    this._ticker = setInterval(
      () => this.setState({ now: Date.now() }),
      TICK_MS
    );
  }

  componentWillUnmount() {
    if (this._ticker) clearInterval(this._ticker);
  }

  _notice(): string | null {
    const { intl, status, latestReadingAt, isCatchingUp } = this.props;
    if (status === 'not-configured')
      return intl.formatMessage(messages.notConfigured);
    if (status === 'unreachable')
      return intl.formatMessage(messages.unreachable);
    if (latestReadingAt == null) return intl.formatMessage(messages.waiting);
    if (isCatchingUp) return intl.formatMessage(messages.catchingUp);
    return null;
  }

  _header(hasReadings: boolean) {
    const { intl, networkName, figures, timeline } = this.props;
    const { now, isSealPressed } = this.state;
    const { blockNum, epoch, slotInEpoch, nodeStartedAt } = figures;
    const latest = timeline.blocks[timeline.blocks.length - 1];
    const chain = [
      [messages.epoch, epoch != null ? formattedNumber(epoch) : null],
      [
        messages.slotInEpoch,
        slotInEpoch != null ? formattedNumber(slotInEpoch) : null,
      ],
      [
        messages.nodeRunning,
        nodeStartedAt != null
          ? formatDuration(intl, (now - nodeStartedAt) / 1000)
          : null,
      ],
    ].filter(([, value]) => value != null) as Array<
      [typeof messages.epoch, string]
    >;
    return (
      <header className={styles.pageHead}>
        <div>
          <div className={styles.headingWrap}>
            <h1>
              {networkName
                ? intl.formatMessage(messages.title, { network: networkName })
                : intl.formatMessage(messages.titleWithoutNetwork)}
            </h1>
            <NetworkPulseInfo label={intl.formatMessage(messages.about)}>
              <p>
                {networkName
                  ? intl.formatMessage(messages.aboutNetwork, {
                      network: networkName,
                    })
                  : intl.formatMessage(messages.aboutWithoutNetwork)}
              </p>
              <p>
                {intl.formatMessage(messages.aboutReading, {
                  interval: formatDuration(intl, PULSE_POLL_MS / 1000),
                  window: formatDuration(intl, PULSE_WINDOW_MS / 1000),
                })}
              </p>
            </NetworkPulseInfo>
          </div>
          {hasReadings && chain.length > 0 && (
            <dl className={styles.chain}>
              {chain.map(([label, value]) => (
                <div key={label.id}>
                  <dt>{intl.formatMessage(label)}</dt>
                  <dd>{value}</dd>
                </div>
              ))}
            </dl>
          )}
        </div>
        {hasReadings && blockNum != null && (
          <div className={styles.tip}>
            <div
              key={blockNum}
              className={classNames(styles.seal, isSealPressed && styles.press)}
              role="img"
              aria-label={intl.formatMessage(messages.latestBlockSeal, {
                block: formattedNumber(blockNum),
              })}
            >
              {formattedNumber(blockNum)}
            </div>
            <div className={styles.tipCaption}>
              {latest
                ? intl.formatMessage(messages.latestBlockAgo, {
                    ago: formatAgo(intl, now - latest.at),
                  })
                : intl.formatMessage(messages.latestBlock)}
            </div>
          </div>
        )}
      </header>
    );
  }

  render() {
    const {
      intl,
      theme,
      status,
      latestReadingAt,
      throughput,
      measuredSeconds,
      praos,
      blockBodyLimit,
      blockBodyLimitSource,
      timeline,
      figures,
      readingsSince,
      lastTransactionsAt,
      hasThroughputMetrics,
      hasBlockMetrics,
      propagation,
    } = this.props;
    const { now } = this.state;
    const drawing = pulseDrawing(theme);
    const notice = this._notice();
    const hasReadings = latestReadingAt != null && status !== 'not-configured';
    const showsThroughput = hasReadings && hasThroughputMetrics;
    const showsPropagation = hasReadings && propagation != null;
    return (
      <div className={classNames(styles.component, drawing.className)}>
        {this._header(hasReadings)}
        {notice && (
          <p
            className={classNames(
              styles.notice,
              status === 'unreachable' && styles.noticeError
            )}
            role="status"
          >
            {notice}
          </p>
        )}
        {latestReadingAt != null && hasReadings && (
          <>
            {(showsThroughput || showsPropagation) && (
              <div
                className={classNames(
                  styles.tiles,
                  !(showsThroughput && showsPropagation) && styles.tilesSingle
                )}
              >
                {showsThroughput && (
                  <NetworkPulseThroughput
                    intl={intl}
                    drawing={drawing}
                    throughput={throughput}
                    measuredSeconds={measuredSeconds}
                    praos={praos}
                    figures={figures}
                    latestReadingAt={latestReadingAt}
                    readingsSince={readingsSince}
                    lastTransactionsAt={lastTransactionsAt}
                    now={now}
                  />
                )}
                {propagation != null && (
                  <NetworkPulsePropagation
                    intl={intl}
                    drawing={drawing}
                    propagation={propagation}
                    latestReadingAt={latestReadingAt}
                    blockNum={figures.blockNum}
                  />
                )}
              </div>
            )}
            {hasBlockMetrics && (
              <NetworkPulseBlocks
                intl={intl}
                drawing={drawing}
                timeline={timeline}
                latestReadingAt={latestReadingAt}
                readingsSince={readingsSince}
                blockBodyLimit={blockBodyLimit}
                blockBodyLimitSource={blockBodyLimitSource}
                figures={figures}
                now={now}
              />
            )}
          </>
        )}
      </div>
    );
  }
}

export default injectIntl(NetworkPulse);
