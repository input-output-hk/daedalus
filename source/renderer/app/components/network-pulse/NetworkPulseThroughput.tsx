import React, { Component } from 'react';
import { defineMessages, FormattedMessage } from 'react-intl';
import classNames from 'classnames';
import type { Intl } from '../../types/i18nTypes';
import { formattedNumber } from '../../utils/formatters';
import {
  MIN_THROUGHPUT_SECONDS,
  PULSE_WINDOW_MS,
  throughputComparison,
} from '../../utils/networkPulse';
import type {
  PraosCeiling,
  PulseFigures,
  PulseThroughput,
} from '../../utils/networkPulse';
import { barMark, round2 } from './networkPulseBrush';
import {
  BrushStroke,
  Measured,
  PIGMENT,
  STOPS,
  StrokeGradient,
  pulseIdPrefix,
} from './NetworkPulseStroke';
import NetworkPulseInfo from './NetworkPulseInfo';
import {
  formatAgo,
  formatDuration,
  formatRate,
  formatSize,
} from './networkPulseFormat';
import styles from './NetworkPulse.scss';

export const messages = defineMessages({
  heading: {
    id: 'networkPulse.throughput.heading',
    defaultMessage: '!!!Throughput',
    description: 'Heading of the throughput tile on the network pulse page.',
  },
  about: {
    id: 'networkPulse.throughput.about',
    defaultMessage: '!!!About throughput',
    description:
      "Accessible name of the throughput tile's info button and of its popover.",
  },
  aboutApplied: {
    id: 'networkPulse.throughput.aboutApplied',
    defaultMessage:
      '!!!Transactions this node applied to its ledger in the last {duration}. Transactions in an endorser block count once a ranking block certifies that endorser block.',
    description:
      'First paragraph of the throughput popover. {duration} is the length of the window, such as "5 min".',
  },
  aboutPraos: {
    id: 'networkPulse.throughput.aboutPraos',
    defaultMessage:
      '!!!The dashed line is the most Praos alone could carry here: one block body of at most {size} every {interval} on average.',
    description:
      'Second paragraph of the throughput popover. {size} is the largest block body the network allows, such as "90.1 kB"; {interval} is the average time between blocks, such as "20 s".',
  },
  aboutTotals: {
    id: 'networkPulse.throughput.aboutTotals',
    defaultMessage:
      '!!!The totals since the node started include blocks it applied while catching up.',
    description: 'Third paragraph of the throughput popover.',
  },
  window: {
    id: 'networkPulse.throughput.window',
    defaultMessage: '!!!Last {duration}',
    description:
      'Caption of the throughput tile: the time the figures cover, such as "5 min", or less while the readings cover less.',
  },
  transactionsPerSecondShort: {
    id: 'networkPulse.throughput.transactionsPerSecondShort',
    defaultMessage: '!!!{rate} TPS',
    description:
      'The measured rate of transactions per second, as shown. {rate} is a number such as "53.1".',
  },
  transactionsPerSecond: {
    id: 'networkPulse.throughput.transactionsPerSecond',
    defaultMessage: '!!!{rate} transactions per second',
    description:
      'The measured rate of transactions per second, as read by a screen reader. {rate} is a number such as "53.1".',
  },
  bytesPerSecondShort: {
    id: 'networkPulse.throughput.bytesPerSecondShort',
    defaultMessage: '!!!{rate} kB/s',
    description:
      'The measured rate of transaction data, as shown. {rate} is a number of kilobytes such as "70.8".',
  },
  bytesPerSecond: {
    id: 'networkPulse.throughput.bytesPerSecond',
    defaultMessage: '!!!{rate} kB per second',
    description:
      'The measured rate of transaction data, as read by a screen reader. {rate} is a number of kilobytes such as "70.8".',
  },
  none: {
    id: 'networkPulse.throughput.none',
    defaultMessage: '!!!No transactions in the last {duration}',
    description:
      'Throughput tile when the node applied no transactions in the window. {duration} is the length of the window, such as "5 min".',
  },
  noneSinceReadings: {
    id: 'networkPulse.throughput.noneSinceReadings',
    defaultMessage: '!!!No transactions since readings began',
    description:
      'Throughput tile when the node applied no transactions since Daedalus began reading it, less than the length of the window ago.',
  },
  lastOne: {
    id: 'networkPulse.throughput.lastOne',
    defaultMessage: '!!!Last one {ago}',
    description:
      'When the node last applied a transaction: "one" is a transaction. Shown in the throughput tile beside "No transactions in the last 5 min", so it is kept short. {ago} is how long ago, such as "12 min ago".',
  },
  measuring: {
    id: 'networkPulse.throughput.measuring',
    defaultMessage: '!!!Measuring',
    description:
      'Throughput tile before the readings cover enough time to measure throughput.',
  },
  measuringProgress: {
    id: 'networkPulse.throughput.measuringProgress',
    defaultMessage: '!!!{measured} of {required} s of readings',
    description:
      'How much of the time needed to measure throughput the readings cover so far. {measured} and {required} are numbers of seconds, such as "12" and "30".',
  },
  praosLegend: {
    id: 'networkPulse.throughput.praosLegend',
    defaultMessage: '!!!Praos at most {rate} kB/s',
    description:
      'Label of the dashed line on the throughput bar: the most transaction data Praos alone could carry. {rate} is a number of kilobytes such as "4.5".',
  },
  measuredLegend: {
    id: 'networkPulse.throughput.measuredLegend',
    defaultMessage: '!!!{ratio} × Praos',
    description:
      'Label at the end of the measured stroke on the throughput bar when it is well above what Praos alone could carry. {ratio} is a number such as "15.7".',
  },
  barLabel: {
    id: 'networkPulse.throughput.barLabel',
    defaultMessage:
      '!!!Measured {measured} kB per second against at most {praos} kB per second under Praos alone',
    description:
      'Accessible name of the throughput bar. {measured} and {praos} are numbers of kilobytes such as "70.8" and "4.5".',
  },
  barLabelMeasuring: {
    id: 'networkPulse.throughput.barLabelMeasuring',
    defaultMessage:
      '!!!Not measured yet. Praos alone carries at most {praos} kB per second',
    description:
      'Accessible name of the throughput bar before throughput is measured. {praos} is a number of kilobytes such as "4.5".',
  },
  sinceNodeStart: {
    id: 'networkPulse.throughput.sinceNodeStart',
    defaultMessage: '!!!Since node start',
    description:
      'Label of the totals the node has applied since it started, in the throughput tile.',
  },
  sinceNodeStartHidden: {
    id: 'networkPulse.throughput.sinceNodeStartHidden',
    defaultMessage: '!!!, transactions applied',
    description:
      'Read by a screen reader straight after the visible label "Since node start", so the label is heard as "Since node start, transactions applied" before the totals. It begins with a comma because it continues that label.',
  },
  totals: {
    id: 'networkPulse.throughput.totals',
    defaultMessage:
      '!!!{count, plural, one {{value} transaction} other {{value} transactions}}, {size}',
    description:
      'The transactions and their size applied since the node started. {value} is the number formatted for display; {size} is a size such as "1.83 GB".',
  },
  mempool: {
    id: 'networkPulse.throughput.mempool',
    defaultMessage: '!!!Mempool',
    description:
      "Label of the number of transactions waiting in the node's mempool.",
  },
  mempoolValue: {
    id: 'networkPulse.throughput.mempoolValue',
    defaultMessage:
      '!!!{count, plural, one {{value} transaction} other {{value} transactions}}',
    description:
      "The number of transactions waiting in the node's mempool. {value} is the number formatted for display.",
  },
});

const BAR = { height: 50, middle: 30, thickness: 14, seed: 41 };

type Props = {
  intl: Intl;
  throughput: PulseThroughput | null;
  measuredSeconds: number;
  praos: PraosCeiling | null;
  figures: PulseFigures;
  latestReadingAt: number;
  readingsSince: number | null;
  lastTransactionsAt: number | null;
  now: number;
};

// Throughput over the window against what Praos alone could carry, with the
// totals since the node started.
export default class NetworkPulseThroughput extends Component<Props> {
  _id = pulseIdPrefix();

  _bar(width: number) {
    const { intl, throughput, praos } = this.props;
    const measured = throughput ? throughput.bytesPerSecond : 0;
    const praosRate = praos ? praos.bytesPerSecond : null;
    const { scale, timesPraos } = throughputComparison(measured, praosRate);
    const { middle, thickness } = BAR;
    const x = (rate: number) => 4 + (rate / scale) * (width - 12);
    // The dry track runs on from the end of the stroke, so it never shows
    // through the stroke's lift.
    const trackFrom = measured > 0 ? x(measured) + 5 : 4;
    const praosX = praosRate != null ? x(praosRate) : null;
    const isLabelLeft = praosX != null && praosX > width * 0.6;
    return (
      <svg
        width={width}
        height={BAR.height}
        aria-hidden="true"
        focusable="false"
      >
        <defs>
          <StrokeGradient
            id={`${this._id}InkRight`}
            pigment={PIGMENT.ink}
            direction="right"
            stops={STOPS.lying}
          />
        </defs>
        {trackFrom < width - 8 && (
          <path
            className={styles.dryTrack}
            d={`M${round2(trackFrom)} ${middle}H${width - 4}`}
          />
        )}
        {measured > 0 && (
          <g className={styles.mark}>
            <BrushStroke
              mark={barMark(4, middle, x(measured) - 4, thickness, BAR.seed)}
              paint={`url(#${this._id}InkRight)`}
            />
          </g>
        )}
        {timesPraos != null && (
          <text
            className={styles.barRatio}
            x={round2(x(measured))}
            y={middle + 21}
            textAnchor="end"
          >
            {intl.formatMessage(messages.measuredLegend, {
              ratio: formattedNumber(timesPraos, 1),
            })}
          </text>
        )}
        {praosX != null && praosRate != null && (
          <>
            {measured > praosRate && (
              <line
                className={styles.praosHalo}
                x1={round2(praosX)}
                x2={round2(praosX)}
                y1={middle - 9}
                y2={middle + 9}
              />
            )}
            <line
              className={styles.praos}
              x1={round2(praosX)}
              x2={round2(praosX)}
              y1={middle - 13}
              y2={middle + 13}
            />
            <text
              className={styles.barLabel}
              x={round2(isLabelLeft ? praosX - 7 : praosX + 7)}
              y={middle - 17}
              textAnchor={isLabelLeft ? 'end' : 'start'}
            >
              {intl.formatMessage(messages.praosLegend, {
                rate: formattedNumber(praosRate / 1000, 1),
              })}
            </text>
          </>
        )}
      </svg>
    );
  }

  _figures() {
    const {
      intl,
      throughput,
      measuredSeconds,
      readingsSince,
      lastTransactionsAt,
      now,
    } = this.props;
    if (!throughput)
      return (
        <div className={styles.measuring}>
          <div className={styles.figureValue}>
            {intl.formatMessage(messages.measuring)}
          </div>
          <div className={styles.figureUnit}>
            {intl.formatMessage(messages.measuringProgress, {
              measured: formattedNumber(Math.floor(measuredSeconds)),
              required: formattedNumber(MIN_THROUGHPUT_SECONDS),
            })}
          </div>
        </div>
      );
    const isIdle = throughput.transactions === 0;
    const tps = formatRate(throughput.transactionsPerSecond);
    const kbps = isIdle
      ? '0'
      : formattedNumber(throughput.bytesPerSecond / 1000, 1);
    const figure = (
      shown: typeof messages.transactionsPerSecondShort,
      read: typeof messages.transactionsPerSecond,
      rate: string
    ) => (
      <div className={classNames(styles.figure, isIdle && styles.isIdle)}>
        <div className={styles.figureValue}>
          <span aria-hidden="true">
            <FormattedMessage
              {...shown}
              values={{
                rate: <span className={styles.figureNumber}>{rate}</span>,
              }}
            />
          </span>
          <span className={styles.srOnly}>
            {intl.formatMessage(read, { rate })}
          </span>
        </div>
      </div>
    );
    return (
      <>
        <div className={styles.figures}>
          {figure(
            messages.transactionsPerSecondShort,
            messages.transactionsPerSecond,
            tps
          )}
          {figure(messages.bytesPerSecondShort, messages.bytesPerSecond, kbps)}
        </div>
        {isIdle && (
          <p className={styles.idleState}>
            <b>
              {readingsSince != null
                ? intl.formatMessage(messages.noneSinceReadings)
                : intl.formatMessage(messages.none, {
                    duration: formatDuration(intl, PULSE_WINDOW_MS / 1000),
                  })}
            </b>
            {lastTransactionsAt != null && (
              <span>
                {intl.formatMessage(messages.lastOne, {
                  ago: formatAgo(intl, now - lastTransactionsAt),
                })}
              </span>
            )}
          </p>
        )}
      </>
    );
  }

  _footer() {
    const { intl, figures } = this.props;
    const { totalTransactions, totalTransactionBytes, mempoolTransactions } =
      figures;
    if (totalTransactions == null && mempoolTransactions == null) return null;
    return (
      <div className={styles.footer}>
        {totalTransactions != null && totalTransactionBytes != null && (
          <div className={styles.keyValue}>
            <div className={styles.key}>
              {intl.formatMessage(messages.sinceNodeStart)}
              <span className={styles.srOnly}>
                {intl.formatMessage(messages.sinceNodeStartHidden)}
              </span>
            </div>
            <div className={styles.value}>
              <FormattedMessage
                {...messages.totals}
                values={{
                  count: totalTransactions,
                  value: <b>{formattedNumber(totalTransactions)}</b>,
                  size: <b>{formatSize(intl, totalTransactionBytes)}</b>,
                }}
              />
            </div>
          </div>
        )}
        {mempoolTransactions != null && (
          <div className={styles.keyValue}>
            <div className={styles.key}>
              {intl.formatMessage(messages.mempool)}
            </div>
            <div className={styles.value}>
              <FormattedMessage
                {...messages.mempoolValue}
                values={{
                  count: mempoolTransactions,
                  value: <b>{formattedNumber(mempoolTransactions)}</b>,
                }}
              />
            </div>
          </div>
        )}
      </div>
    );
  }

  render() {
    const { intl, throughput, praos, latestReadingAt, readingsSince } =
      this.props;
    const praosRate = praos
      ? formattedNumber(praos.bytesPerSecond / 1000, 1)
      : '';
    let barLabel: string | null = null;
    if (praos && throughput)
      barLabel = intl.formatMessage(messages.barLabel, {
        measured: formattedNumber(throughput.bytesPerSecond / 1000, 1),
        praos: praosRate,
      });
    else if (praos)
      barLabel = intl.formatMessage(messages.barLabelMeasuring, {
        praos: praosRate,
      });
    const covered =
      readingsSince != null
        ? (latestReadingAt - readingsSince) / 1000
        : PULSE_WINDOW_MS / 1000;
    return (
      <section className={styles.sheet} aria-labelledby={`${this._id}heading`}>
        <div className={styles.sheetHead}>
          <div className={styles.headingWrap}>
            <h2 id={`${this._id}heading`}>
              {intl.formatMessage(messages.heading)}
            </h2>
            <NetworkPulseInfo label={intl.formatMessage(messages.about)}>
              <p>
                {intl.formatMessage(messages.aboutApplied, {
                  duration: formatDuration(intl, PULSE_WINDOW_MS / 1000),
                })}
              </p>
              {praos && (
                <p>
                  {intl.formatMessage(messages.aboutPraos, {
                    size: formatSize(intl, praos.maxBlockBodySize),
                    interval: formatDuration(intl, praos.blockIntervalSeconds),
                  })}
                </p>
              )}
              <p>{intl.formatMessage(messages.aboutTotals)}</p>
            </NetworkPulseInfo>
          </div>
          <span className={styles.sheetCaption}>
            {intl.formatMessage(messages.window, {
              duration: formatDuration(intl, covered),
            })}
          </span>
        </div>
        {this._figures()}
        <div
          role={barLabel ? 'img' : undefined}
          aria-label={barLabel || undefined}
          aria-hidden={barLabel ? undefined : true}
        >
          <Measured className={styles.bar} defaultWidth={480}>
            {(width) => this._bar(width)}
          </Measured>
        </div>
        {this._footer()}
      </section>
    );
  }
}
