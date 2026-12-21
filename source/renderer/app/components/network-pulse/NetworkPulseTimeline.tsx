import React, { Component, createRef } from 'react';
import { defineMessages } from 'react-intl';
import classNames from 'classnames';
import { PopOver } from 'react-polymorph/lib/components/PopOver';
import type { Intl } from '../../types/i18nTypes';
import { formattedNumber } from '../../utils/formatters';
import {
  PULSE_POLL_MS,
  PULSE_WINDOW_MS,
  endorserStrokeShare,
  rankingStrokeShare,
} from '../../utils/networkPulse';
import type {
  PulseBlock,
  PulseBlockRange,
  PulseCertificate,
  PulseTimeline,
} from '../../utils/networkPulse';
import { round2 } from './networkPulseBrush';
import type { BrushKind } from './networkPulseBrush';
import { markGeometry } from './networkPulseGeometry';
import type { MarkGeometry } from './networkPulseGeometry';
import { WASH, washTilePhase } from './networkPulseWash';
import NetworkPulseWashLayer from './NetworkPulseWashLayer';
import type { WashLift, WashMark } from './NetworkPulseWashLayer';
import {
  BrushStroke,
  PIGMENT,
  STOPS,
  StrokeGradient,
  pulseIdPrefix,
} from './NetworkPulseStroke';
import { POPOVER_THEME } from './NetworkPulseInfo';
import {
  formatAgo,
  formatDuration,
  formatSize,
  formatTransactions,
  messages as unitMessages,
} from './networkPulseFormat';
import styles from './NetworkPulse.scss';

export const messages = defineMessages({
  limit: {
    id: 'networkPulse.blocks.limitLine',
    defaultMessage: '!!!{size} limit',
    description:
      'Label of the dashed line on the blocks timeline at the largest block body the network allows. {size} is a size such as "90.1 kB".',
  },
  axisStart: {
    id: 'networkPulse.blocks.axisStart',
    defaultMessage: '!!!{duration} ago',
    description:
      'Label at the start of the blocks timeline\'s time axis. {duration} is the length of the timeline, such as "5 min".',
  },
  axisNow: {
    id: 'networkPulse.blocks.axisNow',
    defaultMessage: '!!!now',
    description: "Label at the end of the blocks timeline's time axis.",
  },
  noneCertified: {
    id: 'networkPulse.blocks.noneCertified',
    defaultMessage: '!!!No endorser blocks certified in the last {duration}',
    description:
      'Shown in the endorser blocks register of the blocks timeline when no ranking block in view certified an endorser block. {duration} is the length of the timeline, such as "5 min".',
  },
  noneCertifiedSinceReadings: {
    id: 'networkPulse.blocks.noneCertifiedSinceReadings',
    defaultMessage: '!!!No endorser blocks certified since readings began',
    description:
      'Shown in the endorser blocks register of the blocks timeline when no ranking block certified an endorser block since Daedalus began reading the node, less than the length of the timeline ago.',
  },
  readingsStart: {
    id: 'networkPulse.blocks.readingsStart',
    defaultMessage: '!!!Readings start',
    description:
      'Label on the blocks timeline where the readings begin, when Daedalus has read the node for less than the length of the timeline.',
  },
  block: {
    id: 'networkPulse.blocks.block',
    defaultMessage: '!!!Block {block}',
    description:
      'First line of the tooltip of a ranking block on the blocks timeline. {block} is the block number.',
  },
  blockEmpty: {
    id: 'networkPulse.blocks.blockEmpty',
    defaultMessage: '!!!{size}, empty',
    description:
      'A ranking block that applied no transactions, in its tooltip and as the latest block. {size} is the block\'s size, or "Size not reported".',
  },
  blockTransactions: {
    id: 'networkPulse.blocks.blockTransactions',
    defaultMessage: '!!!{size}, {transactions}',
    description:
      'A ranking block with transactions of its own, in its tooltip and as the latest block. {size} is the block\'s size, or "Size not reported"; {transactions} is a number of transactions, such as "1,922 transactions".',
  },
  blockCertified: {
    id: 'networkPulse.blocks.blockCertified',
    defaultMessage: '!!!{size}, certified an endorser block',
    description:
      'A ranking block that certified an endorser block, in its tooltip and as the latest block. {size} is the block\'s size, or "Size not reported".',
  },
  blockArrivedWithBlock: {
    id: 'networkPulse.blocks.blockArrivedWithBlock',
    defaultMessage: '!!!{size}, arrived with block {block}',
    description:
      'Tooltip of a ranking block that arrived together with one other block between two readings, so what each applied is not known. {size} is the block\'s size, or "Size not reported"; {block} is the other block\'s number.',
  },
  blockArrivedWithBlocks: {
    id: 'networkPulse.blocks.blockArrivedWithBlocks',
    defaultMessage: '!!!{size}, arrived with blocks {blocks}',
    description:
      'Tooltip of a ranking block that arrived together with other blocks between two readings, so what each applied is not known. {size} is the block\'s size, or "Size not reported"; {blocks} names the other blocks, such as "15,706 and 15,707" or "15,706 to 15,709".',
  },
  blocksPair: {
    id: 'networkPulse.blocks.blocksPair',
    defaultMessage: '!!!{first} and {second}',
    description: 'Two block numbers, in a ranking or endorser block tooltip.',
  },
  blocksRange: {
    id: 'networkPulse.blocks.blocksRange',
    defaultMessage: '!!!{first} to {last}',
    description:
      'A run of three or more block numbers, in a ranking or endorser block tooltip.',
  },
  sizeNotReported: {
    id: 'networkPulse.blocks.sizeNotReported',
    defaultMessage: '!!!Size not reported',
    description:
      "In place of a ranking block's size when the node did not report it, because the block arrived with later ones between two readings.",
  },
  arrived: {
    id: 'networkPulse.blocks.arrived',
    defaultMessage: '!!!Arrived {ago}',
    description:
      'Last line of a ranking block\'s tooltip. {ago} is how long ago, such as "18 s ago".',
  },
  arrivedAfterSlot: {
    id: 'networkPulse.blocks.arrivedAfterSlot',
    defaultMessage: '!!!Arrived {ago}, {seconds} s after its slot began',
    description:
      'Last line of a ranking block\'s tooltip when the node reported how long after the start of its slot the block arrived. {ago} is how long ago, such as "18 s ago"; {seconds} is a number of seconds, such as "0.55".',
  },
  endorserBlock: {
    id: 'networkPulse.blocks.endorserBlock',
    defaultMessage: '!!!Endorser block',
    description:
      'First line of the tooltip of a certified endorser block on the blocks timeline.',
  },
  endorserApplied: {
    id: 'networkPulse.blocks.endorserApplied',
    defaultMessage: '!!!{transactions}, {size}',
    description:
      'The transactions applied with a certified endorser block, in its tooltip. {transactions} is a number of transactions, such as "1,922 transactions"; {size} is their size, such as "2.59 MB".',
  },
  endorserCertifiedIn: {
    id: 'networkPulse.blocks.endorserCertifiedIn',
    defaultMessage: '!!!Certified in block {block}',
    description:
      "Last line of a certified endorser block's tooltip. {block} is the number of the ranking block that certified it.",
  },
  endorserAppliedWith: {
    id: 'networkPulse.blocks.endorserAppliedWith',
    defaultMessage: '!!!Applied with blocks {blocks}, which arrived together',
    description:
      'Last line of a certified endorser block\'s tooltip when the ranking block that certified it arrived with others between two readings. {blocks} names the blocks, such as "15,706 and 15,707".',
  },
});

// The timeline's geometry: the ranking register above the line, the
// endorser register below it, and the axis under both.
export const TIMELINE = { top: 20, ranking: 100, endorser: 66, height: 212 };
const BASE = TIMELINE.top + TIMELINE.ranking;
// Blocks that arrived in one reading stand a stroke's width apart, the
// latest at the reading.
const LAG_PX = 12;
const RANKING_WIDTH = { ink: 12.5, dry: 10.5 };
const ENDORSER_WIDTH = 11;
// The height each register's wash may reach: short of the limit line above,
// and just past the axis below.
const WASH_ROOM = {
  ranking: TIMELINE.ranking - 2,
  endorser: TIMELINE.endorser + 2,
};
// The new marks' ink-in reveal runs left to right over this long.
const REVEAL_MS = 520;

const sizeText = (intl: Intl, bytes: number | null) =>
  bytes != null
    ? formatSize(intl, bytes)
    : intl.formatMessage(messages.sizeNotReported);

// "15,706 and 15,707" or "15,706 to 15,708", leaving out the block being
// described.
const blockRange = (
  intl: Intl,
  { first, last }: PulseBlockRange,
  except: number | null = null
): string => {
  const numbers: Array<number> = [];
  for (let n = first; n <= last; n++) if (n !== except) numbers.push(n);
  if (numbers.length === 1) return formattedNumber(numbers[0]);
  if (numbers.length === 2)
    return intl.formatMessage(messages.blocksPair, {
      first: formattedNumber(numbers[0]),
      second: formattedNumber(numbers[1]),
    });
  return intl.formatMessage(messages.blocksRange, {
    first: formattedNumber(numbers[0]),
    last: formattedNumber(numbers[numbers.length - 1]),
  });
};

// What a ranking block was: its size and what it applied, or the blocks it
// arrived with.
export const describeBlock = (intl: Intl, block: PulseBlock): string => {
  const size = sizeText(intl, block.bytes);
  if (block.kind === 'empty')
    return intl.formatMessage(messages.blockEmpty, { size });
  if (block.kind === 'own' && block.transactions != null)
    return intl.formatMessage(messages.blockTransactions, {
      size,
      transactions: formatTransactions(intl, block.transactions),
    });
  if (block.kind === 'certifying')
    return intl.formatMessage(messages.blockCertified, { size });
  return size;
};

const describeTogether = (intl: Intl, block: PulseBlock): string => {
  const { together } = block;
  if (!together) return describeBlock(intl, block);
  const others = together.last - together.first;
  return intl.formatMessage(
    others === 1
      ? messages.blockArrivedWithBlock
      : messages.blockArrivedWithBlocks,
    {
      size: sizeText(intl, block.bytes),
      block: blockRange(intl, together, block.blockNum),
      blocks: blockRange(intl, together, block.blockNum),
    }
  );
};

type TimelineMark = {
  key: string;
  x: number;
  // Where the tooltip points: the stroke's tip.
  y: number;
  block: PulseBlock | null;
  certificate: PulseCertificate | null;
  // The mark that lights with this one: a certifying block and its
  // endorser stroke.
  pair: string | null;
  hit: [number, number];
  kind: BrushKind;
  len: number;
  width: number;
  seed: number;
};

type Layout = {
  marks: Array<TimelineMark>;
  x: (at: number) => number;
  pxPerMs: number;
};

// Each mark's hit area reaches halfway to its neighbours in its register,
// at most 10 px each way, so the pointer finds the nearest mark when marks
// stand close.
const hitSpans = (xs: Array<number>): Array<[number, number]> =>
  xs.map((x, i) => [
    Math.max(3, Math.min(10, i ? (x - xs[i - 1]) / 2 : 10)),
    Math.max(3, Math.min(10, i < xs.length - 1 ? (xs[i + 1] - x) / 2 : 10)),
  ]);

const layout = (
  timeline: PulseTimeline,
  width: number,
  latestReadingAt: number,
  blockBodyLimit: number | null
): Layout => {
  const span = width - 14;
  const t0 = latestReadingAt - PULSE_WINDOW_MS;
  const x = (at: number) => 6 + ((at - t0) / PULSE_WINDOW_MS) * span;
  // Heights are against the limit, or the largest block in view when the
  // limit is not known.
  const sizes = timeline.blocks
    .map(({ bytes }) => bytes)
    .filter((bytes): bytes is number => bytes != null);
  const reference =
    blockBodyLimit != null
      ? blockBodyLimit
      : (sizes.length && Math.max(...sizes)) || null;
  const largest = Math.max(
    0,
    ...timeline.certificates.map(({ bytes }) => bytes)
  );
  const certXs = timeline.certificates.map(({ at }) => x(at));
  const blockXs = timeline.blocks.map(({ at, lag }) => x(at) - lag * LAG_PX);
  const certHits = hitSpans(certXs);
  const blockHits = hitSpans(blockXs);
  const certified = new Set(
    timeline.certificates.map(({ blockNum }) => blockNum)
  );
  const marks: Array<TimelineMark> = [
    ...timeline.certificates.map((certificate, i) => {
      const len =
        TIMELINE.endorser * endorserStrokeShare(certificate.bytes, largest) - 4;
      return {
        key: `e${certificate.blockNum}`,
        x: certXs[i],
        y: BASE + len + 4,
        block: null,
        certificate,
        pair: `b${certificate.blockNum}`,
        hit: certHits[i],
        kind: 'eb' as BrushKind,
        len,
        width: ENDORSER_WIDTH,
        seed: certificate.blockNum * 7 + 5,
      };
    }),
    ...timeline.blocks.map((block, i) => {
      const len = TIMELINE.ranking * rankingStrokeShare(block.bytes, reference);
      const kind: BrushKind = block.kind === 'empty' ? 'dry' : 'ink';
      return {
        key: `b${block.blockNum}`,
        x: blockXs[i],
        y: BASE - len - 4,
        block,
        certificate: null,
        pair: certified.has(block.blockNum) ? `e${block.blockNum}` : null,
        hit: blockHits[i],
        kind,
        len,
        width: RANKING_WIDTH[kind === 'dry' ? 'dry' : 'ink'],
        seed: block.blockNum * 7 + 3,
      };
    }),
  ];
  // The arrow keys step through the marks in time order.
  marks.sort((a, b) => a.x - b.x);
  return { marks, x, pxPerMs: span / PULSE_WINDOW_MS };
};

type Props = {
  intl: Intl;
  width: number;
  timeline: PulseTimeline;
  latestReadingAt: number;
  // When the readings in view began, while they cover less than the window.
  readingsSince: number | null;
  blockBodyLimit: number | null;
  now: number;
  // The accessible name: what the timeline shows, in words.
  label: string;
};

type State = {
  readingAt: number | null;
  // The marks of the previous reading, and those new at this one.
  seen: Set<string>;
  fresh: Set<string>;
  // The page has just opened: every mark inks in, left to right.
  isRevealing: boolean;
  // Alternates at each reading, so the drift restarts.
  isFlipped: boolean;
  active: string | null;
};

type WashProps = {
  marks: Array<WashMark>;
  lifts: Array<WashLift>;
};

// The Blocks timeline: ranking blocks as ink strokes rising from a line,
// each certified endorser block as an indigo stroke hanging from the block
// that certified it, the wash behind both, over the last 5 minutes.
export default class NetworkPulseTimeline extends Component<Props, State> {
  state: State = {
    readingAt: null,
    seen: new Set(),
    fresh: new Set(),
    isRevealing: true,
    isFlipped: false,
    active: null,
  };

  _id = pulseIdPrefix();
  _plot = createRef<HTMLDivElement>();
  _layoutArgs: Array<unknown> = [];
  _layout: Layout | null = null;
  // The geometry of the marks in the current layout, carried from one layout
  // to the next for the marks that stay.
  _geometry = new Map<string, MarkGeometry>();
  _washArgs: Array<unknown> = [];
  _wash: WashProps = { marks: [], lifts: [] };

  static getDerivedStateFromProps(props: Props, state: State) {
    if (props.latestReadingAt === state.readingAt) return null;
    const keys = [
      ...props.timeline.blocks.map(({ blockNum }) => `b${blockNum}`),
      ...props.timeline.certificates.map(({ blockNum }) => `e${blockNum}`),
    ];
    const isFirst = state.readingAt == null;
    return {
      readingAt: props.latestReadingAt,
      seen: new Set(keys),
      fresh: new Set(isFirst ? [] : keys.filter((k) => !state.seen.has(k))),
      isRevealing: isFirst,
      isFlipped: !state.isFlipped,
      active:
        state.active != null && keys.includes(state.active)
          ? state.active
          : null,
    };
  }

  _getLayout(): Layout {
    const { timeline, width, latestReadingAt, blockBodyLimit } = this.props;
    const args = [timeline, width, latestReadingAt, blockBodyLimit];
    if (!this._layout || args.some((arg, i) => arg !== this._layoutArgs[i])) {
      this._layoutArgs = args;
      this._layout = layout(timeline, width, latestReadingAt, blockBodyLimit);
      this._geometry = markGeometry(
        this._geometry,
        this._layout.marks,
        WASH_ROOM
      );
    }
    return this._layout;
  }

  // The wash's marks and lifts change only with the layout and the new
  // marks, so the wash is not drawn again on hover or as times tick.
  _getWash(current: Layout): WashProps {
    const { fresh } = this.state;
    const args = [current, fresh];
    if (args.every((arg, i) => arg === this._washArgs[i])) return this._wash;
    this._washArgs = args;
    this._wash = {
      marks: current.marks.map(({ key, kind, x, len }) => ({
        key,
        kind: kind === 'bar' ? 'ink' : kind,
        x,
        len,
        lean: this._geometry.get(key).lean,
        shape: this._geometry.get(key).wash,
        isFresh: fresh.has(key),
      })),
      lifts: current.marks.map(({ key, kind, x }) => ({
        key,
        x,
        y: kind === 'eb' ? BASE + 1 : BASE,
        d: this._geometry.get(key).outline,
      })),
    };
    return this._wash;
  }

  _activate = (key: string | null) => this.setState({ active: key });

  _onKeyDown = (event: React.KeyboardEvent<HTMLDivElement>) => {
    const { active } = this.state;
    if (event.key === 'Escape') {
      if (active != null) this._activate(null);
      return;
    }
    if (event.key !== 'ArrowRight' && event.key !== 'ArrowLeft') return;
    event.preventDefault();
    const { marks } = this._getLayout();
    if (!marks.length) return;
    const step = event.key === 'ArrowRight' ? 1 : -1;
    const index = marks.findIndex(({ key }) => key === active);
    let next = index + step;
    if (index < 0) next = step < 0 ? marks.length - 1 : 0;
    this._activate(marks[Math.max(0, Math.min(marks.length - 1, next))].key);
  };

  _onBlur = () => this._activate(null);

  _onMarkEnter = (event: React.MouseEvent<SVGGElement>) =>
    this._activate(event.currentTarget.getAttribute('data-mark'));

  _onMarkLeave = () => this._activate(null);

  _tooltip(mark: TimelineMark) {
    const { intl, now } = this.props;
    const { block, certificate } = mark;
    let lines: Array<string> = [];
    if (certificate) {
      lines = [
        intl.formatMessage(messages.endorserBlock),
        intl.formatMessage(messages.endorserApplied, {
          transactions: formatTransactions(intl, certificate.transactions),
          size: formatSize(intl, certificate.bytes),
        }),
        certificate.together
          ? intl.formatMessage(messages.endorserAppliedWith, {
              blocks: blockRange(intl, certificate.together),
            })
          : intl.formatMessage(messages.endorserCertifiedIn, {
              block: formattedNumber(certificate.blockNum),
            }),
      ];
    } else if (block) {
      const ago = formatAgo(intl, now - block.at);
      lines = [
        intl.formatMessage(messages.block, {
          block: formattedNumber(block.blockNum),
        }),
        describeTogether(intl, block),
        block.delaySeconds != null
          ? intl.formatMessage(messages.arrivedAfterSlot, {
              ago,
              seconds: formattedNumber(block.delaySeconds, 2),
            })
          : intl.formatMessage(messages.arrived, { ago }),
      ];
    }
    return (
      <div className={styles.tooltip} id={`${this._id}tooltip`}>
        {lines.map((line, i) =>
          i === 0 ? <b key="title">{line}</b> : <div key={line}>{line}</div>
        )}
      </div>
    );
  }

  _furniture() {
    const { intl, width, blockBodyLimit, timeline, readingsSince } = this.props;
    const ticks = [0, 1, 2, 3, 4, 5];
    const windowMinutes = PULSE_WINDOW_MS / 60000;
    const span = width - 14;
    const tickLabel = (k: number) => {
      if (k === 0)
        return intl.formatMessage(messages.axisStart, {
          duration: formatDuration(intl, PULSE_WINDOW_MS / 1000),
        });
      if (k === 5) return intl.formatMessage(messages.axisNow);
      return intl.formatMessage(unitMessages.minutes, {
        minutes: formattedNumber((windowMinutes * (5 - k)) / 5),
      });
    };
    const tickAnchor = (k: number) => {
      if (k === 0) return 'start';
      return k === 5 ? 'end' : 'middle';
    };
    const tickTextX = (k: number, tx: number) => {
      if (k === 0) return 0;
      return k === 5 ? width : tx;
    };
    return (
      <>
        {blockBodyLimit != null && (
          <>
            <line
              className={styles.limit}
              x1="0"
              x2={width}
              y1={TIMELINE.top}
              y2={TIMELINE.top}
            />
            <text
              className={styles.limitLabel}
              x={width}
              y={TIMELINE.top - 7}
              textAnchor="end"
            >
              {intl.formatMessage(messages.limit, {
                size: formatSize(intl, blockBodyLimit),
              })}
            </text>
          </>
        )}
        {ticks.map((k) => {
          const tx = 6 + (k / 5) * span;
          return (
            <g key={k}>
              <line
                className={styles.tick}
                x1={round2(tx)}
                x2={round2(tx)}
                y1={BASE - 4}
                y2={BASE + 4}
              />
              <text
                className={styles.axis}
                x={round2(tickTextX(k, tx))}
                y={TIMELINE.height - 4}
                textAnchor={tickAnchor(k)}
              >
                {tickLabel(k)}
              </text>
            </g>
          );
        })}
        <line
          className={styles.baseline}
          x1="0"
          x2={width}
          y1={BASE + 0.5}
          y2={BASE + 0.5}
        />
        {!timeline.certificates.length && (
          <text
            className={styles.emptyCaption}
            x={round2(width / 2)}
            y={BASE + TIMELINE.endorser / 2 + 4}
            textAnchor="middle"
          >
            {readingsSince != null
              ? intl.formatMessage(messages.noneCertifiedSinceReadings)
              : intl.formatMessage(messages.noneCertified, {
                  duration: formatDuration(intl, PULSE_WINDOW_MS / 1000),
                })}
          </text>
        )}
      </>
    );
  }

  _readingsStart(bx: number) {
    const { intl, width } = this.props;
    const nearRight = bx > width - 110;
    return (
      <>
        <rect
          className={styles.before}
          style={{ fill: `url(#${this._id}hatch)` }}
          x="0"
          y={TIMELINE.top}
          width={round2(Math.max(0, bx))}
          height={TIMELINE.ranking + TIMELINE.endorser}
        />
        <line
          className={styles.beforeLine}
          x1={round2(bx)}
          x2={round2(bx)}
          y1={TIMELINE.top}
          y2={BASE + TIMELINE.endorser}
        />
        <text
          className={styles.limitLabel}
          x={round2(nearRight ? bx - 6 : bx + 6)}
          y={TIMELINE.top + 16}
          textAnchor={nearRight ? 'end' : 'start'}
        >
          {intl.formatMessage(messages.readingsStart)}
        </text>
      </>
    );
  }

  _mark(mark: TimelineMark, activeKeys: Set<string | null>) {
    const { width } = this.props;
    const { fresh } = this.state;
    const isEndorser = mark.kind === 'eb';
    const { brush } = this._geometry.get(mark.key);
    let paint: string | undefined = `url(#${this._id}InkUp)`;
    if (isEndorser) paint = `url(#${this._id}IndigoDown)`;
    else if (mark.kind === 'dry') paint = undefined;
    const delay = { '--d': `${Math.round((mark.x / width) * REVEAL_MS)}ms` };
    return (
      <g
        key={mark.key}
        className={classNames(
          styles.mark,
          isEndorser ? styles.down : styles.up,
          mark.block && mark.block.kind === 'unknown' && styles.unknown,
          fresh.has(mark.key) && styles.isNew,
          activeKeys.has(mark.key) && styles.active
        )}
        style={delay as React.CSSProperties}
        data-mark={mark.key}
        onMouseEnter={this._onMarkEnter}
        onMouseLeave={this._onMarkLeave}
      >
        <rect
          className={styles.hit}
          x={round2(mark.x - mark.hit[0])}
          y={isEndorser ? BASE + 2 : TIMELINE.top - 4}
          width={round2(mark.hit[0] + mark.hit[1])}
          height={isEndorser ? TIMELINE.endorser : TIMELINE.ranking + 6}
        />
        <g className={styles.ink}>
          <g
            transform={`translate(${round2(mark.x)} ${
              isEndorser ? BASE + 1 : BASE
            })`}
          >
            <BrushStroke mark={brush} paint={paint} isIndigo={isEndorser} />
          </g>
        </g>
      </g>
    );
  }

  render() {
    const { width, label, readingsSince } = this.props;
    const { isRevealing, isFlipped, active } = this.state;
    const current = this._getLayout();
    const wash = this._getWash(current);
    const activeMark = current.marks.find(({ key }) => key === active);
    // The mark and its pair light together.
    const activeKeys = new Set(
      activeMark ? [activeMark.key, activeMark.pair] : []
    );
    const drift = {
      className: isFlipped ? styles.driftA : styles.driftB,
      style: {
        '--drift': `${round2(-PULSE_POLL_MS * current.pxPerMs)}px`,
      } as React.CSSProperties,
    };
    // The texture tiles are anchored to a fixed moment, so the texture
    // under a mark moves with it.
    const phase = washTilePhase(current.x(0));
    const getReferenceClientRect = () => {
      const plot = this._plot.current;
      const rect = plot
        ? plot.getBoundingClientRect()
        : { left: 0, top: 0, width: 0, height: 0 };
      const left = rect.left + (activeMark ? activeMark.x : 0);
      const top = rect.top + (activeMark ? activeMark.y : 0);
      return {
        width: 0,
        height: 0,
        left,
        right: left,
        top,
        bottom: top,
        x: left,
        y: top,
        toJSON: () => null,
      } as DOMRect;
    };
    return (
      <PopOver
        visible={activeMark != null}
        content={activeMark ? this._tooltip(activeMark) : ''}
        placement={activeMark && activeMark.certificate ? 'bottom' : 'top'}
        getReferenceClientRect={getReferenceClientRect}
        offset={[0, 10]}
        duration={0}
        maxWidth="none"
        role="tooltip"
        aria={{ content: null, expanded: false }}
        themeVariables={{
          ...POPOVER_THEME,
          '--rp-pop-over-font-size': '12px',
          '--rp-pop-over-line-height': '17px',
          '--rp-pop-over-padding': '7px 10px',
        }}
        contentClassName={styles.plotFrame}
      >
        {/* The timeline is one image to assistive technology; its marks are
        reached with the arrow keys once it has focus, each with its tooltip. */}
        {/* eslint-disable-next-line jsx-a11y/no-noninteractive-element-interactions */}
        <div
          ref={this._plot}
          className={classNames(
            styles.plot,
            isRevealing && styles.reveal,
            activeMark && styles.hasActive
          )}
          role="img"
          aria-label={label}
          aria-describedby={activeMark ? `${this._id}tooltip` : undefined}
          // eslint-disable-next-line jsx-a11y/no-noninteractive-tabindex
          tabIndex={0}
          onKeyDown={this._onKeyDown}
          onBlur={this._onBlur}
        >
          <div
            className={styles.washLayer}
            style={activeMark ? { opacity: WASH.hover } : undefined}
            aria-hidden="true"
          >
            <div
              className={classNames(styles.drift, drift.className)}
              style={drift.style}
            >
              <NetworkPulseWashLayer
                idPrefix={`${this._id}wash`}
                width={width}
                height={TIMELINE.height}
                base={BASE}
                phase={phase}
                marks={wash.marks}
                lifts={wash.lifts}
              />
            </div>
          </div>
          <svg
            width={width}
            height={TIMELINE.height}
            aria-hidden="true"
            focusable="false"
          >
            <defs>
              <StrokeGradient
                id={`${this._id}InkUp`}
                pigment={PIGMENT.ink}
                direction="up"
                stops={STOPS.rising}
              />
              <StrokeGradient
                id={`${this._id}IndigoDown`}
                pigment={PIGMENT.indigo}
                direction="down"
                stops={STOPS.hanging}
              />
              <clipPath id={`${this._id}clip`}>
                <rect x="0" y="0" width={width} height={TIMELINE.height} />
              </clipPath>
              <pattern
                id={`${this._id}hatch`}
                width="7"
                height="7"
                patternUnits="userSpaceOnUse"
                patternTransform="rotate(45)"
              >
                <line className={styles.hatch} x1="0" y1="0" x2="0" y2="7" />
              </pattern>
            </defs>
            {this._furniture()}
            <g clipPath={`url(#${this._id}clip)`}>
              <g
                className={classNames(styles.drift, drift.className)}
                style={drift.style}
              >
                {readingsSince != null &&
                  this._readingsStart(current.x(readingsSince))}
                {current.marks
                  .filter(({ kind }) => kind === 'eb')
                  .map((mark) => this._mark(mark, activeKeys))}
                {current.marks
                  .filter(({ kind }) => kind !== 'eb')
                  .map((mark) => this._mark(mark, activeKeys))}
              </g>
            </g>
          </svg>
        </div>
      </PopOver>
    );
  }
}
