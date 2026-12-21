import React, { Component } from 'react';
import { defineMessages, FormattedMessage } from 'react-intl';
import classNames from 'classnames';
import type { Intl } from '../../types/i18nTypes';
import { formattedNumber } from '../../utils/formatters';
import {
  PROPAGATION_LINE,
  PROPAGATION_LINE_SECONDS,
  PROPAGATION_MIN_SAMPLES,
  PROPAGATION_SAMPLE_SIZE,
  PROPAGATION_WELL_BELOW,
  propagationLevel,
} from '../../utils/networkPulse';
import type {
  PropagationLevel,
  PulsePropagation,
} from '../../utils/networkPulse';
import { barMark, barOutline, round2 } from './networkPulseBrush';
import {
  BrushStroke,
  Measured,
  PIGMENT,
  PendingGlyph,
  STOPS,
  StrokeGradient,
  pulseIdPrefix,
} from './NetworkPulseStroke';
import NetworkPulseInfo from './NetworkPulseInfo';
import { formatShare, messages as unitMessages } from './networkPulseFormat';
import styles from './NetworkPulse.scss';

export const messages = defineMessages({
  heading: {
    id: 'networkPulse.propagation.heading',
    defaultMessage: '!!!Propagation',
    description:
      'Heading of the propagation tile on the network pulse page: how quickly new blocks reach this node.',
  },
  about: {
    id: 'networkPulse.propagation.about',
    defaultMessage: '!!!About propagation',
    description:
      "Accessible name of the propagation tile's info button and of its popover.",
  },
  aboutMeasure: {
    id: 'networkPulse.propagation.aboutMeasure',
    defaultMessage:
      "!!!How quickly new blocks reach this node: the time from the start of a block's slot until this node has it. The large figure is the latest block's time. The shares are the node's own, over its last {count} blocks at most, reported once it has fetched {minimum} blocks since it started.",
    description:
      'First paragraph of the propagation popover. {count} is a number such as "1,080"; {minimum} is a number such as "45". Both are fixed numbers above one, so "blocks" needs no singular form.',
  },
  aboutLine: {
    id: 'networkPulse.propagation.aboutLine',
    defaultMessage:
      "!!!Cardano's timing is designed for a block to reach about {line} % of the network within {seconds} s, and the line on the {seconds} s row marks that figure. When the {seconds} s share falls below it, its stroke and figure turn ochre; under {wellBelow} % (a threshold Daedalus sets), they turn vermilion. The latest block's figure turns ochre when it took more than {seconds} s.",
    description:
      'Second paragraph of the propagation popover. {line} and {wellBelow} are percentages such as "95" and "90"; {seconds} is a number of seconds such as "5". Ochre and vermilion are the colours the stroke and figure turn.',
  },
  aboutNode: {
    id: 'networkPulse.propagation.aboutNode',
    defaultMessage:
      "!!!A low share reflects this node's connection, peers or clock, and does not by itself show the network is at risk.",
    description: 'Third paragraph of the propagation popover.',
  },
  sampleSize: {
    id: 'networkPulse.propagation.sampleSize',
    defaultMessage: '!!!Up to {count} blocks',
    description:
      'Caption of the propagation tile: how many of its latest blocks the node measures its shares over. {count} is a number such as "1,080". It is a fixed number above one, so "blocks" needs no singular form.',
  },
  latestBlock: {
    id: 'networkPulse.propagation.latestBlock',
    defaultMessage: '!!!latest block',
    description:
      "Under the propagation tile's large figure: the time from the start of the latest block's slot until it reached this node.",
  },
  latestBlockAccessible: {
    id: 'networkPulse.propagation.latestBlockAccessible',
    defaultMessage: '!!!Latest block, {seconds} s after its slot began',
    description:
      'The propagation tile\'s large figure, as read by a screen reader. {seconds} is a number such as "0.55".',
  },
  latestBlockLateAccessible: {
    id: 'networkPulse.propagation.latestBlockLateAccessible',
    defaultMessage:
      '!!!Latest block, {seconds} s after its slot began, more than {lateAfter} s',
    description:
      'The propagation tile\'s large figure, as read by a screen reader, when the latest block reached this node late. {seconds} is a number such as "6.84"; {lateAfter} is the number of seconds after which a block counts as late, such as "5".',
  },
  within: {
    id: 'networkPulse.propagation.within',
    defaultMessage: '!!!within {seconds} s',
    description:
      'Label of a propagation row: the share of blocks that reached this node within this many seconds of the start of their slot.',
  },
  rowPending: {
    id: 'networkPulse.propagation.rowPending',
    defaultMessage: '!!!Within {seconds} s: not reported yet',
    description:
      'Accessible name of a propagation row before the node reports its shares.',
  },
  row: {
    id: 'networkPulse.propagation.row',
    defaultMessage: '!!!Within {seconds} s: {share} % of blocks',
    description:
      'Accessible name of a propagation row. {share} is a percentage such as "93.2".',
  },
  rowOnLine: {
    id: 'networkPulse.propagation.rowOnLine',
    defaultMessage:
      '!!!Within {seconds} s: {share} % of blocks, at or above the {line} % line',
    description:
      'Accessible name of the propagation row that carries the line, when its share is at or above it. {share} is a percentage such as "99.9"; {line} is a percentage such as "95".',
  },
  rowBelowLine: {
    id: 'networkPulse.propagation.rowBelowLine',
    defaultMessage:
      '!!!Within {seconds} s: {share} % of blocks, below the {line} % line. {late} % of blocks took {seconds} s or more to reach this node.',
    description:
      'Accessible name of the propagation row that carries the line, when its share is below it. {share} and {late} are percentages such as "93.2" and "6.8"; {line} is a percentage such as "95".',
  },
  rowWellBelowLine: {
    id: 'networkPulse.propagation.rowWellBelowLine',
    defaultMessage:
      '!!!Within {seconds} s: {share} % of blocks, well below the {line} % line. {late} % of blocks took {seconds} s or more to reach this node.',
    description:
      'Accessible name of the propagation row that carries the line, when its share is under the lower threshold. {share} and {late} are percentages such as "84.2" and "15.8"; {line} is a percentage such as "95".',
  },
  line: {
    id: 'networkPulse.propagation.line',
    defaultMessage: '!!!{line} % line',
    description:
      'Label of the line on a propagation row: about this share of the network should have a block within that many seconds. {line} is a percentage such as "95".',
  },
  pending: {
    id: 'networkPulse.propagation.pending',
    defaultMessage: '!!!Ready after the node fetches {minimum} blocks',
    description:
      'Propagation tile before the node reports its shares, which it does once it has fetched this many blocks since it started. {minimum} is a number such as "45". It is a fixed number above one, so "blocks" needs no singular form.',
  },
});

const ROW = { height: 18, middle: 9, thickness: 6.5, seed: 61 };
// The end of every stroke re-wets at each new block, row after row.
const REWET_STAGGER_MS = 140;

const LEVEL_PIGMENT: Record<PropagationLevel, string> = {
  on: PIGMENT.ink,
  below: PIGMENT.ochre,
  well: PIGMENT.error,
};

type Props = {
  intl: Intl;
  propagation: PulsePropagation;
  latestReadingAt: number;
  blockNum: number | null;
};

type State = {
  readingAt: number | null;
  level: PropagationLevel | null;
  five: number | null;
  blockNum: number | null;
  // The level changed at this reading: the 5 s stroke is brushed again in
  // its new pigment over the old one as it fades.
  rebrush: { level: PropagationLevel; five: number } | null;
  // A new block arrived at this reading: the strokes re-wet.
  rewetAt: number | null;
};

type Row = {
  seconds: number;
  share: number | null;
};

// How quickly new blocks reach this node: the latest block's delay, and the
// node's own shares within 1, 3 and 5 s, the 5 s row against the line.
export default class NetworkPulsePropagation extends Component<Props, State> {
  state: State = {
    readingAt: null,
    level: null,
    five: null,
    blockNum: null,
    rebrush: null,
    rewetAt: null,
  };

  _id = pulseIdPrefix();

  static getDerivedStateFromProps(props: Props, state: State) {
    if (props.latestReadingAt === state.readingAt) return null;
    const five = props.propagation.withinFiveSeconds;
    const level = propagationLevel(five);
    const isFirst = state.readingAt == null;
    return {
      readingAt: props.latestReadingAt,
      level,
      five,
      blockNum: props.blockNum,
      rebrush:
        !isFirst &&
        state.level != null &&
        state.five != null &&
        level != null &&
        level !== state.level
          ? { level: state.level, five: state.five }
          : null,
      rewetAt:
        !isFirst && props.blockNum !== state.blockNum
          ? props.latestReadingAt
          : null,
    };
  }

  _rowLabel({ seconds, share }: Row, level: PropagationLevel | null): string {
    const { intl } = this.props;
    const formattedSeconds = formattedNumber(seconds);
    if (share == null)
      return intl.formatMessage(messages.rowPending, {
        seconds: formattedSeconds,
      });
    const values = {
      seconds: formattedSeconds,
      share: formattedNumber(share * 100, 1),
      line: formattedNumber(PROPAGATION_LINE * 100),
      late: formattedNumber((1 - share) * 100, 1),
    };
    if (seconds !== PROPAGATION_LINE_SECONDS)
      return intl.formatMessage(messages.row, values);
    if (level === 'well')
      return intl.formatMessage(messages.rowWellBelowLine, values);
    if (level === 'below')
      return intl.formatMessage(messages.rowBelowLine, values);
    return intl.formatMessage(messages.rowOnLine, values);
  }

  _stroke(row: Row, index: number, width: number) {
    const { intl } = this.props;
    const { level, rebrush, rewetAt, readingAt } = this.state;
    const { middle, thickness } = ROW;
    const seed = ROW.seed + index;
    const hasLine = row.seconds === PROPAGATION_LINE_SECONDS;
    const rowLevel: PropagationLevel = (hasLine && level) || 'on';
    const id = (name: string) => `${this._id}r${index}${name}`;
    const length = (share: number) => Math.max(0, share * (width - 6));
    if (row.share == null)
      return (
        <svg
          width={width}
          height={ROW.height}
          aria-hidden="true"
          focusable="false"
        >
          <path className={styles.dryTrack} d={`M3 ${middle}H${width - 3}`} />
        </svg>
      );
    const ghost = hasLine ? rebrush : null;
    const lineX = 3 + PROPAGATION_LINE * (width - 6);
    return (
      <svg
        width={width}
        height={ROW.height}
        aria-hidden="true"
        focusable="false"
      >
        <defs>
          <StrokeGradient
            id={id('on')}
            pigment={LEVEL_PIGMENT.on}
            direction="right"
            stops={STOPS.lying}
          />
          <StrokeGradient
            id={id('below')}
            pigment={LEVEL_PIGMENT.below}
            direction="right"
            stops={STOPS.lyingOchre}
          />
          <StrokeGradient
            id={id('well')}
            pigment={LEVEL_PIGMENT.well}
            direction="right"
            stops={STOPS.lying}
          />
          <linearGradient id={id('wet')} x1="0" y1="0" x2="1" y2="0">
            <stop
              offset=".5"
              style={{ stopColor: LEVEL_PIGMENT[rowLevel], stopOpacity: 0 }}
            />
            <stop
              offset="1"
              style={{ stopColor: LEVEL_PIGMENT[rowLevel], stopOpacity: 0.55 }}
            />
          </linearGradient>
          {ghost && (
            <clipPath id={id('reveal')}>
              <rect
                key={readingAt || 0}
                className={styles.revealRect}
                x="0"
                y="-4"
                width={width}
                height="26"
              />
            </clipPath>
          )}
        </defs>
        <line
          className={styles.track}
          x1="2"
          x2={width - 2}
          y1={middle + 0.5}
          y2={middle + 0.5}
        />
        {ghost && (
          <g
            key={`ghost${readingAt || 0}`}
            className={classNames(styles.mark, styles.ghost)}
          >
            <BrushStroke
              mark={barMark(3, middle, length(ghost.five), thickness, seed)}
              paint={`url(#${id(ghost.level)})`}
            />
          </g>
        )}
        <g
          key={ghost ? `stroke${readingAt || 0}` : 'stroke'}
          className={classNames(styles.mark, ghost && styles.rebrush)}
          clipPath={ghost ? `url(#${id('reveal')})` : undefined}
        >
          <BrushStroke
            mark={barMark(3, middle, length(row.share), thickness, seed)}
            paint={`url(#${id(rowLevel)})`}
          />
        </g>
        {rewetAt != null && (
          <path
            key={`rewet${rewetAt}`}
            className={styles.rewet}
            style={
              {
                fill: `url(#${id('wet')})`,
                '--wd': `${index * REWET_STAGGER_MS}ms`,
              } as React.CSSProperties
            }
            d={barOutline(3, middle, length(row.share), thickness, seed)}
          />
        )}
        {hasLine && (
          <>
            <line
              className={styles.propagationLineHalo}
              x1={round2(lineX)}
              x2={round2(lineX)}
              y1={middle - 6.5}
              y2={middle + 6.5}
            />
            <line
              className={styles.propagationLine}
              x1={round2(lineX)}
              x2={round2(lineX)}
              y1={middle - 7}
              y2={middle + 7}
            />
            <text
              className={styles.lineLabel}
              x={round2(lineX + 2)}
              y={middle + 19}
              textAnchor="end"
            >
              {intl.formatMessage(messages.line, {
                line: formattedNumber(PROPAGATION_LINE * 100),
              })}
            </text>
          </>
        )}
      </svg>
    );
  }

  render() {
    const { intl, propagation } = this.props;
    const { level } = this.state;
    const rows: Array<Row> = [
      { seconds: 1, share: propagation.withinOneSecond },
      { seconds: 3, share: propagation.withinThreeSeconds },
      { seconds: 5, share: propagation.withinFiveSeconds },
    ];
    const isReady = rows.some(({ share }) => share != null);
    const delay = propagation.latestDelaySeconds;
    const isLate = delay != null && delay > PROPAGATION_LINE_SECONDS;
    const seconds = delay != null ? formattedNumber(delay, 2) : '';
    return (
      <section
        className={classNames(styles.sheet, styles.propagation)}
        aria-labelledby={`${this._id}heading`}
      >
        <div className={styles.sheetHead}>
          <div className={styles.headingWrap}>
            <h2 id={`${this._id}heading`}>
              {intl.formatMessage(messages.heading)}
            </h2>
            <NetworkPulseInfo label={intl.formatMessage(messages.about)}>
              <p>
                {intl.formatMessage(messages.aboutMeasure, {
                  count: formattedNumber(PROPAGATION_SAMPLE_SIZE),
                  minimum: formattedNumber(PROPAGATION_MIN_SAMPLES),
                })}
              </p>
              <p>
                {intl.formatMessage(messages.aboutLine, {
                  line: formattedNumber(PROPAGATION_LINE * 100),
                  seconds: formattedNumber(PROPAGATION_LINE_SECONDS),
                  wellBelow: formattedNumber(PROPAGATION_WELL_BELOW * 100),
                })}
              </p>
              <p>{intl.formatMessage(messages.aboutNode)}</p>
            </NetworkPulseInfo>
          </div>
          {isReady && (
            <span className={styles.sheetCaption}>
              {intl.formatMessage(messages.sampleSize, {
                count: formattedNumber(PROPAGATION_SAMPLE_SIZE),
              })}
            </span>
          )}
        </div>
        {delay != null && (
          <div className={classNames(styles.figure, isLate && styles.isLate)}>
            <div className={styles.figureValue} aria-hidden="true">
              <FormattedMessage
                {...unitMessages.seconds}
                values={{
                  seconds: (
                    <span className={styles.figureNumber}>{seconds}</span>
                  ),
                }}
              />
            </div>
            <div className={styles.figureUnit} aria-hidden="true">
              {intl.formatMessage(messages.latestBlock)}
            </div>
            <span className={styles.srOnly}>
              {isLate
                ? intl.formatMessage(messages.latestBlockLateAccessible, {
                    seconds,
                    lateAfter: formattedNumber(PROPAGATION_LINE_SECONDS),
                  })
                : intl.formatMessage(messages.latestBlockAccessible, {
                    seconds,
                  })}
            </span>
          </div>
        )}
        <div
          className={classNames(
            styles.rows,
            propagation.withinFiveSeconds != null && styles.hasLine
          )}
        >
          {rows.map((row, index) => {
            const hasLine = row.seconds === PROPAGATION_LINE_SECONDS;
            return (
              <div
                key={row.seconds}
                className={styles.row}
                role="img"
                aria-label={this._rowLabel(row, level)}
              >
                <span className={styles.rowLabel}>
                  {intl.formatMessage(messages.within, {
                    seconds: formattedNumber(row.seconds),
                  })}
                </span>
                <Measured className={styles.rowBar} defaultWidth={180}>
                  {(width) => this._stroke(row, index, width)}
                </Measured>
                <span
                  className={classNames(
                    styles.rowValue,
                    row.share == null && styles.isWaiting,
                    hasLine && level === 'below' && styles.levelBelow,
                    hasLine && level === 'well' && styles.levelWell
                  )}
                >
                  {row.share != null ? formatShare(intl, row.share) : ''}
                </span>
              </div>
            );
          })}
        </div>
        {!isReady && (
          <p className={styles.pendingNote}>
            <PendingGlyph />
            <span>
              {intl.formatMessage(messages.pending, {
                minimum: formattedNumber(PROPAGATION_MIN_SAMPLES),
              })}
            </span>
          </p>
        )}
      </section>
    );
  }
}
