import React from 'react';
import { defineMessages, injectIntl } from 'react-intl';
import classNames from 'classnames';
import type { Intl } from '../../types/i18nTypes';
import { formattedNumber } from '../../utils/formatters';
import type {
  BlockBodyLimitSource,
  PraosCeiling,
  PulseBlock,
  PulseEndorsement,
  PulsePropagation,
  PulseThroughput,
} from '../../utils/networkPulse';
import type { NetworkPulseStatus } from '../../stores/NetworkPulseStore';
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
  intro: {
    id: 'networkPulse.intro',
    defaultMessage:
      "!!!What this computer's node sees of the network, read from the node's own metrics every {interval} while this page is open.",
    description:
      'Introduction of the network pulse page. {interval} is a duration such as "2 s".',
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
  throughputHeading: {
    id: 'networkPulse.throughput.heading',
    defaultMessage: '!!!Throughput',
    description: 'Heading of the throughput section of the network pulse.',
  },
  transactionsPerSecond: {
    id: 'networkPulse.throughput.transactionsPerSecond',
    defaultMessage: '!!!transactions per second',
    description: 'Label under the transactions-per-second figure.',
  },
  bytesPerSecond: {
    id: 'networkPulse.throughput.bytesPerSecond',
    defaultMessage: '!!!kB of transactions per second',
    description:
      'Label under the transaction data rate figure, in kilobytes (1,000 bytes) per second.',
  },
  praosPerSecond: {
    id: 'networkPulse.throughput.praosPerSecond',
    defaultMessage: '!!!kB per second at most under Praos',
    description:
      'Label under the figure for the most transaction data Praos alone could carry, in kilobytes per second.',
  },
  throughputWindow: {
    id: 'networkPulse.throughput.window',
    defaultMessage:
      '!!!Over the last {duration}, from the transactions in the blocks this node added to its chain, with the transactions of the endorser blocks they certify.',
    description:
      'What the throughput figures measure. {duration} is the time they cover, such as "4 min 10 s".',
  },
  throughputMeasuring: {
    id: 'networkPulse.throughput.measuring',
    defaultMessage: '!!!Throughput shows once the readings cover {duration}.',
    description:
      'Shown until the readings cover enough time for a throughput figure. {duration} is a duration such as "30 s".',
  },
  praosNote: {
    id: 'networkPulse.throughput.praosNote',
    defaultMessage:
      "!!!The dashed line is the most Praos alone could carry here: one block body of at most {size} every {interval} on average. The limit is the one in this network's genesis; the interval is the slot length divided by the active slot coefficient.",
    description:
      'What the dashed Praos line in the throughput section measures. {size} is a size such as "90.1 kB", {interval} a duration such as "20 s".',
  },
  praosNoteCurrent: {
    id: 'networkPulse.throughput.praosNoteCurrent',
    defaultMessage:
      '!!!The dashed line is the most Praos alone could carry here: one block body of at most {size} every {interval} on average. The limit is the one this network currently allows; the interval is the slot length divided by the active slot coefficient.',
    description:
      'What the dashed Praos line in the throughput section measures when the wallet reports the limit. {size} is a size such as "90.1 kB", {interval} a duration such as "20 s".',
  },
  measuredLegend: {
    id: 'networkPulse.throughput.measuredLegend',
    defaultMessage: '!!!Measured',
    description: 'Legend of the measured throughput bar.',
  },
  praosLegend: {
    id: 'networkPulse.throughput.praosLegend',
    defaultMessage: '!!!Praos at most',
    description: 'Legend of the dashed Praos line.',
  },
  blocksHeading: {
    id: 'networkPulse.blocks.heading',
    defaultMessage: '!!!Blocks',
    description: 'Heading of the blocks section of the network pulse.',
  },
  blocksCaption: {
    id: 'networkPulse.blocks.caption',
    defaultMessage:
      '!!!Each stroke is a block this node added to its chain in the last {duration}, drawn to its size.',
    description:
      'What the strokes in the blocks timeline show. {duration} is a duration such as "5 min".',
  },
  blocksLimit: {
    id: 'networkPulse.blocks.limit',
    defaultMessage:
      "!!!The dashed line is the largest block body this network's genesis allows, {size}.",
    description:
      'What the dashed line in the blocks timeline shows. {size} is a size such as "90.1 kB".',
  },
  blocksLimitCurrent: {
    id: 'networkPulse.blocks.limitCurrent',
    defaultMessage:
      '!!!The dashed line is the largest block body this network currently allows, {size}.',
    description:
      'What the dashed line in the blocks timeline shows when the wallet reports the limit. {size} is a size such as "90.1 kB".',
  },
  blocksUnknownSize: {
    id: 'networkPulse.blocks.unknownSize',
    defaultMessage:
      '!!!A short pale stroke is a block that arrived with another between two readings; the node reports the size of the latest block alone.',
    description:
      'Shown when the blocks timeline has blocks whose size the node did not report.',
  },
  blocksWashes: {
    id: 'networkPulse.blocks.washes',
    defaultMessage:
      '!!!Washes behind the strokes mark when this node fetched endorser block data it needed, {size} in this window. Transactions it already held are not fetched, so this is not the size of the endorser blocks.',
    description:
      'What the washes in the blocks timeline show. {size} is a size such as "1.2 MB".',
  },
  blocksLatest: {
    id: 'networkPulse.blocks.latest',
    defaultMessage: '!!!Latest block {block}, {size}.',
    description:
      'The latest block in the timeline. {block} is its number, {size} its size such as "26.3 kB".',
  },
  blocksLatestWithoutSize: {
    id: 'networkPulse.blocks.latestWithoutSize',
    defaultMessage: '!!!Latest block {block}.',
    description:
      'The latest block in the timeline when its size is unknown. {block} is its number.',
  },
  blocksNone: {
    id: 'networkPulse.blocks.none',
    defaultMessage: '!!!No block in this window yet.',
    description: 'Shown while the blocks timeline has no block.',
  },
  axisStart: {
    id: 'networkPulse.blocks.axisStart',
    defaultMessage: '!!!{duration} ago',
    description:
      'Label at the left end of the blocks timeline. {duration} is a duration such as "5 min".',
  },
  axisNow: {
    id: 'networkPulse.blocks.axisNow',
    defaultMessage: '!!!now',
    description: 'Label at the right end of the blocks timeline.',
  },
  propagationHeading: {
    id: 'networkPulse.propagation.heading',
    defaultMessage: '!!!How fast blocks reach this node',
    description: 'Heading of the block propagation section.',
  },
  propagationWithin: {
    id: 'networkPulse.propagation.within',
    defaultMessage: '!!!within {seconds} s',
    description:
      'Row label in the block propagation section. {seconds} is 1, 3 or 5.',
  },
  propagationCaption: {
    id: 'networkPulse.propagation.caption',
    defaultMessage:
      '!!!The share of up to the last {count} blocks this node fetched that arrived within each time of the start of their slot.',
    description:
      'What the block propagation bars show. {count} is the number of blocks the node keeps, such as "1,080".',
  },
  propagationPending: {
    id: 'networkPulse.propagation.pending',
    defaultMessage:
      '!!!The node reports these shares once it has fetched {count} blocks.',
    description:
      'Shown until the node reports block propagation shares. {count} is a number such as "45".',
  },
  propagationLatest: {
    id: 'networkPulse.propagation.latest',
    defaultMessage:
      '!!!The latest block arrived {seconds} s after its slot began.',
    description:
      'The delay of the latest fetched block. {seconds} is a number such as "0.69".',
  },
  seconds: {
    id: 'networkPulse.duration.seconds',
    defaultMessage: '!!!{seconds} s',
    description: 'A duration in seconds, as in "20 s".',
  },
  minutes: {
    id: 'networkPulse.duration.minutes',
    defaultMessage: '!!!{minutes} min',
    description: 'A duration in whole minutes, as in "5 min".',
  },
  minutesSeconds: {
    id: 'networkPulse.duration.minutesSeconds',
    defaultMessage: '!!!{minutes} min {seconds} s',
    description: 'A duration in minutes and seconds, as in "4 min 10 s".',
  },
  kilobytes: {
    id: 'networkPulse.size.kilobytes',
    defaultMessage: '!!!{value} kB',
    description: 'A size in kilobytes (1,000 bytes), as in "90.1 kB".',
  },
  megabytes: {
    id: 'networkPulse.size.megabytes',
    defaultMessage: '!!!{value} MB',
    description: 'A size in megabytes (1,000,000 bytes), as in "1.2 MB".',
  },
  percent: {
    id: 'networkPulse.percent',
    defaultMessage: '!!!{value} %',
    description: 'A share in per cent, as in "92.1 %".',
  },
});

// The node keeps the delays of this many distinct-slot blocks for its
// propagation shares, and reports them once it holds this many.
const PROPAGATION_SAMPLE_SIZE = 1080;
const PROPAGATION_MIN_SAMPLES = 45;

type Props = {
  intl: Intl;
  networkName: string | null | undefined;
  status: NetworkPulseStatus;
  pollSeconds: number;
  windowMs: number;
  minThroughputSeconds: number;
  latestReadingAt: number | null;
  throughput: PulseThroughput | null;
  praos: PraosCeiling | null;
  maxBlockBodySize: number | null;
  // Where the limit came from: the wallet, or the network's genesis.
  blockBodyLimitSource: BlockBodyLimitSource;
  blocks: Array<PulseBlock>;
  endorsements: Array<PulseEndorsement>;
  // Whether any reading carries the metrics a section is drawn from; a
  // section whose metrics the node does not report is left out.
  hasThroughputMetrics: boolean;
  hasBlockMetrics: boolean;
  hasLeiosMetrics: boolean;
  isCatchingUp: boolean;
  propagation: PulsePropagation | null;
};

const formatDuration = (intl: Intl, totalSeconds: number): string => {
  const rounded = Math.round(totalSeconds);
  const minutes = Math.floor(rounded / 60);
  const seconds = rounded % 60;
  if (minutes === 0)
    return intl.formatMessage(messages.seconds, {
      seconds: formattedNumber(seconds),
    });
  return seconds === 0
    ? intl.formatMessage(messages.minutes, {
        minutes: formattedNumber(minutes),
      })
    : intl.formatMessage(messages.minutesSeconds, {
        minutes: formattedNumber(minutes),
        seconds: formattedNumber(seconds),
      });
};

const formatSize = (intl: Intl, bytes: number): string =>
  bytes >= 1_000_000
    ? intl.formatMessage(messages.megabytes, {
        value: formattedNumber(bytes / 1_000_000, 1),
      })
    : intl.formatMessage(messages.kilobytes, {
        value: formattedNumber(bytes / 1000, 1),
      });

const formatShare = (intl: Intl, share: number): string =>
  intl.formatMessage(messages.percent, {
    value: formattedNumber(share * 100, 1),
  });

// A tapered vertical stroke rising from the baseline, leaning a little, with a
// rounded tip: the mark a loaded brush leaves when lifted.
const strokePath = (x: number, base: number, height: number): string => {
  const foot = 8;
  const tip = 2;
  const lean = height * 0.04;
  const top = base - height;
  return [
    `M${x - foot / 2} ${base}`,
    `C${x - foot / 2} ${base - height * 0.45} ${x + lean - tip} ${base - height * 0.7} ${x + lean - tip / 2} ${top}`,
    `Q${x + lean} ${top - 2} ${x + lean + tip / 2} ${top}`,
    `C${x + lean + tip} ${base - height * 0.7} ${x + foot / 2} ${base - height * 0.45} ${x + foot / 2} ${base}`,
    'Z',
  ].join(' ');
};

// A horizontal stroke for the throughput bar, heavy at the start and lifting
// off at the end.
const barPath = (length: number, middle: number): string => {
  const end = Math.max(length, 6);
  return [
    `M0 ${middle - 6}`,
    `Q${end * 0.6} ${middle - 5.2} ${end - 2} ${middle - 2.5}`,
    `Q${end + 1.5} ${middle} ${end - 2} ${middle + 2.5}`,
    `Q${end * 0.6} ${middle + 5.6} 0 ${middle + 6}`,
    'Z',
  ].join(' ');
};

const STRIP = { width: 720, height: 168, top: 14, base: 140 };
const BAR = { width: 720, height: 40, middle: 20 };

type StripProps = {
  intl: Intl;
  windowMs: number;
  latestReadingAt: number;
  blocks: Array<PulseBlock>;
  endorsements: Array<PulseEndorsement>;
  maxBlockBodySize: number | null;
};

function BlocksStrip({
  intl,
  windowMs,
  latestReadingAt,
  blocks,
  endorsements,
  maxBlockBodySize,
}: StripProps) {
  const start = latestReadingAt - windowMs;
  const xFor = (at: number) =>
    Math.min(STRIP.width, Math.max(0, ((at - start) / windowMs) * STRIP.width));
  const largest = Math.max(
    maxBlockBodySize ?? 0,
    ...blocks.map(({ bytes }) => bytes ?? 0)
  );
  const scale = largest > 0 ? largest * 1.12 : 1;
  const plotHeight = STRIP.base - STRIP.top;
  const heightFor = (bytes: number) =>
    Math.max(3, (bytes / scale) * plotHeight);
  const mostEndorsed = Math.max(1, ...endorsements.map(({ bytes }) => bytes));
  const limitY =
    maxBlockBodySize != null
      ? STRIP.base - (maxBlockBodySize / scale) * plotHeight
      : null;
  return (
    <svg
      className={styles.strip}
      viewBox={`0 0 ${STRIP.width} ${STRIP.height}`}
      role="img"
      aria-hidden="true"
      focusable="false"
    >
      <defs>
        <filter
          id="network-pulse-wash"
          x="-40%"
          y="-20%"
          width="180%"
          height="140%"
        >
          <feGaussianBlur stdDeviation="5" />
        </filter>
      </defs>
      {endorsements.map(({ from, to, bytes }) => {
        // A pool of diluted colour where the data arrived, broader than the
        // interval so it reads as a wash; its depth follows the amount.
        const share = Math.min(1, bytes / mostEndorsed);
        const width = Math.max(26, xFor(to) - xFor(from) + 18);
        return (
          <rect
            key={`wash-${from}`}
            className={styles.wash}
            x={(xFor(from) + xFor(to) - width) / 2}
            y={STRIP.base - plotHeight * 0.62}
            width={width}
            height={plotHeight * 0.62}
            rx={12}
            filter="url(#network-pulse-wash)"
            style={{ opacity: 0.1 + 0.18 * share }}
          />
        );
      })}
      <line
        className={styles.baseline}
        x1={0}
        x2={STRIP.width}
        y1={STRIP.base + 0.5}
        y2={STRIP.base + 0.5}
      />
      {limitY != null && (
        <line
          className={styles.limit}
          x1={0}
          x2={STRIP.width}
          y1={limitY}
          y2={limitY}
        />
      )}
      {blocks.map(({ at, blockNum, bytes }) => (
        <path
          key={`block-${blockNum}-${at}`}
          className={classNames(
            styles.stroke,
            bytes == null && styles.strokeUnknownSize
          )}
          d={strokePath(
            xFor(at),
            STRIP.base,
            bytes == null ? 8 : heightFor(bytes)
          )}
        />
      ))}
      <text className={styles.axisLabel} x={0} y={STRIP.height - 6}>
        {intl.formatMessage(messages.axisStart, {
          duration: formatDuration(intl, windowMs / 1000),
        })}
      </text>
      <text
        className={styles.axisLabel}
        x={STRIP.width}
        y={STRIP.height - 6}
        textAnchor="end"
      >
        {intl.formatMessage(messages.axisNow)}
      </text>
    </svg>
  );
}

type BarProps = {
  measured: number;
  ceiling: number | null;
};

function ThroughputBar({ measured, ceiling }: BarProps) {
  const scale = Math.max(measured, ceiling ?? 0) * 1.15 || 1;
  const xFor = (value: number) => (value / scale) * BAR.width;
  return (
    <svg
      className={styles.bar}
      viewBox={`0 0 ${BAR.width} ${BAR.height}`}
      role="img"
      aria-hidden="true"
      focusable="false"
    >
      <line
        className={styles.baseline}
        x1={0}
        x2={BAR.width}
        y1={BAR.middle + 0.5}
        y2={BAR.middle + 0.5}
      />
      <path className={styles.stroke} d={barPath(xFor(measured), BAR.middle)} />
      {ceiling != null && (
        <line
          className={styles.limit}
          x1={xFor(ceiling)}
          x2={xFor(ceiling)}
          y1={2}
          y2={BAR.height - 2}
        />
      )}
    </svg>
  );
}

function Figure({
  value,
  label,
  isPraos = false,
}: {
  value: string;
  label: string;
  isPraos?: boolean;
}) {
  return (
    <div className={classNames(styles.figure, isPraos && styles.figurePraos)}>
      <div className={styles.figureValue}>{value}</div>
      <div className={styles.figureLabel}>{label}</div>
    </div>
  );
}

function PropagationRow({
  label,
  share,
  text,
}: {
  label: string;
  share: number;
  text: string;
}) {
  return (
    <div className={styles.propagationRow}>
      <div className={styles.propagationLabel}>{label}</div>
      <svg
        className={styles.propagationBar}
        viewBox={`0 0 ${BAR.width} ${BAR.height}`}
        preserveAspectRatio="none"
        aria-hidden="true"
        focusable="false"
      >
        <line
          className={styles.baseline}
          x1={0}
          x2={BAR.width}
          y1={BAR.middle + 0.5}
          y2={BAR.middle + 0.5}
        />
        <path
          className={styles.stroke}
          d={barPath(share * BAR.width, BAR.middle)}
        />
      </svg>
      <div className={styles.propagationValue}>{text}</div>
    </div>
  );
}

// A Dojo build's network pulse: throughput against what Praos alone could
// carry, each block as an ink stroke with endorser block data as washes
// behind, and how quickly blocks reach this node.
function NetworkPulse({
  intl,
  networkName,
  status,
  pollSeconds,
  windowMs,
  minThroughputSeconds,
  latestReadingAt,
  throughput,
  praos,
  maxBlockBodySize,
  blockBodyLimitSource,
  blocks,
  endorsements,
  hasThroughputMetrics,
  hasBlockMetrics,
  hasLeiosMetrics,
  isCatchingUp,
  propagation,
}: Props) {
  const title = networkName
    ? intl.formatMessage(messages.title, { network: networkName })
    : intl.formatMessage(messages.titleWithoutNetwork);
  let notice: string | null = null;
  if (status === 'not-configured')
    notice = intl.formatMessage(messages.notConfigured);
  else if (status === 'unreachable')
    notice = intl.formatMessage(messages.unreachable);
  else if (latestReadingAt == null)
    notice = intl.formatMessage(messages.waiting);
  else if (isCatchingUp) notice = intl.formatMessage(messages.catchingUp);

  const latestBlock = blocks[blocks.length - 1];
  let latestBlockText = intl.formatMessage(messages.blocksNone);
  if (latestBlock && latestBlock.bytes != null)
    latestBlockText = intl.formatMessage(messages.blocksLatest, {
      block: formattedNumber(latestBlock.blockNum),
      size: formatSize(intl, latestBlock.bytes),
    });
  else if (latestBlock)
    latestBlockText = intl.formatMessage(messages.blocksLatestWithoutSize, {
      block: formattedNumber(latestBlock.blockNum),
    });
  const endorsedBytes = endorsements.reduce((sum, { bytes }) => sum + bytes, 0);
  const shares =
    propagation &&
    [
      [1, propagation.withinOneSecond],
      [3, propagation.withinThreeSeconds],
      [5, propagation.withinFiveSeconds],
    ].filter((row): row is [number, number] => row[1] != null);

  return (
    <div className={styles.component}>
      <header className={styles.header}>
        <h1>{title}</h1>
        <p>
          {intl.formatMessage(messages.intro, {
            interval: formatDuration(intl, pollSeconds),
          })}
        </p>
      </header>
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
      {latestReadingAt != null && status !== 'not-configured' && (
        <>
          {hasThroughputMetrics && (
            <section className={styles.section}>
              <h2>{intl.formatMessage(messages.throughputHeading)}</h2>
              {throughput ? (
                <>
                  <div className={styles.figures}>
                    <Figure
                      value={formattedNumber(
                        throughput.transactionsPerSecond,
                        2
                      )}
                      label={intl.formatMessage(messages.transactionsPerSecond)}
                    />
                    <Figure
                      value={formattedNumber(
                        throughput.bytesPerSecond / 1000,
                        1
                      )}
                      label={intl.formatMessage(messages.bytesPerSecond)}
                    />
                    {praos && (
                      <Figure
                        isPraos
                        value={formattedNumber(praos.bytesPerSecond / 1000, 1)}
                        label={intl.formatMessage(messages.praosPerSecond)}
                      />
                    )}
                  </div>
                  <ThroughputBar
                    measured={throughput.bytesPerSecond}
                    ceiling={praos ? praos.bytesPerSecond : null}
                  />
                  <div className={styles.legend} aria-hidden="true">
                    <span className={styles.legendMeasured}>
                      {intl.formatMessage(messages.measuredLegend)}
                    </span>
                    {praos && (
                      <span className={styles.legendPraos}>
                        {intl.formatMessage(messages.praosLegend)}
                      </span>
                    )}
                  </div>
                  <p className={styles.caption}>
                    {intl.formatMessage(messages.throughputWindow, {
                      duration: formatDuration(intl, throughput.seconds),
                    })}
                  </p>
                  {praos && (
                    <p className={styles.caption}>
                      {intl.formatMessage(
                        blockBodyLimitSource === 'wallet'
                          ? messages.praosNoteCurrent
                          : messages.praosNote,
                        {
                          size: formatSize(intl, praos.maxBlockBodySize),
                          interval: formatDuration(
                            intl,
                            praos.blockIntervalSeconds
                          ),
                        }
                      )}
                    </p>
                  )}
                </>
              ) : (
                <p className={styles.caption}>
                  {intl.formatMessage(messages.throughputMeasuring, {
                    duration: formatDuration(intl, minThroughputSeconds),
                  })}
                </p>
              )}
            </section>
          )}

          {hasBlockMetrics && (
            <section className={styles.section}>
              <h2>{intl.formatMessage(messages.blocksHeading)}</h2>
              <BlocksStrip
                intl={intl}
                windowMs={windowMs}
                latestReadingAt={latestReadingAt}
                blocks={blocks}
                endorsements={endorsements}
                maxBlockBodySize={maxBlockBodySize}
              />
              <p className={styles.caption}>
                {latestBlockText}{' '}
                {intl.formatMessage(messages.blocksCaption, {
                  duration: formatDuration(intl, windowMs / 1000),
                })}
                {maxBlockBodySize != null && (
                  <>
                    {' '}
                    {intl.formatMessage(
                      blockBodyLimitSource === 'wallet'
                        ? messages.blocksLimitCurrent
                        : messages.blocksLimit,
                      {
                        size: formatSize(intl, maxBlockBodySize),
                      }
                    )}
                  </>
                )}
              </p>
              {blocks.some(({ bytes }) => bytes == null) && (
                <p className={styles.caption}>
                  {intl.formatMessage(messages.blocksUnknownSize)}
                </p>
              )}
              {hasLeiosMetrics && (
                <p className={styles.caption}>
                  {intl.formatMessage(messages.blocksWashes, {
                    size: formatSize(intl, endorsedBytes),
                  })}
                </p>
              )}
            </section>
          )}

          {propagation && (
            <section className={styles.section}>
              <h2>{intl.formatMessage(messages.propagationHeading)}</h2>
              {shares && shares.length > 0 ? (
                <>
                  {shares.map(([seconds, share]) => (
                    <PropagationRow
                      key={seconds}
                      label={intl.formatMessage(messages.propagationWithin, {
                        seconds: formattedNumber(seconds),
                      })}
                      share={share}
                      text={formatShare(intl, share)}
                    />
                  ))}
                  <p className={styles.caption}>
                    {intl.formatMessage(messages.propagationCaption, {
                      count: formattedNumber(PROPAGATION_SAMPLE_SIZE),
                    })}
                  </p>
                </>
              ) : (
                <p className={styles.caption}>
                  {intl.formatMessage(messages.propagationPending, {
                    count: formattedNumber(PROPAGATION_MIN_SAMPLES),
                  })}
                </p>
              )}
              {propagation.latestDelaySeconds != null && (
                <p className={styles.caption}>
                  {intl.formatMessage(messages.propagationLatest, {
                    seconds: formattedNumber(propagation.latestDelaySeconds, 2),
                  })}
                </p>
              )}
            </section>
          )}
        </>
      )}
    </div>
  );
}

export default injectIntl(NetworkPulse);
