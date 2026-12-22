import React from 'react';
import classNames from 'classnames';
import type { PropagationLevel } from '../../utils/networkPulse';
import badgeIcon from '../../assets/images/sidebar/network-pulse-ic.inline.svg';
import { barMark, barOutline, round2 } from './networkPulseBrush';
import type { BrushKind } from './networkPulseBrush';
import { markGeometry } from './networkPulseGeometry';
import type { MarkGeometry } from './networkPulseGeometry';
import { WASH, washTilePhase } from './networkPulseWash';
import NetworkPulseWashLayer from './NetworkPulseWashLayer';
import type { WashLift, WashMark } from './NetworkPulseWashLayer';
import {
  BrushLegendGlyph,
  BrushStroke,
  PIGMENT,
  STOPS,
  StrokeGradient,
} from './NetworkPulseStroke';
import type {
  DrawnMark,
  PropagationBarProps,
  PulseDrawing,
  ThroughputBarProps,
  TimelineArt,
  TimelineFrame,
} from './networkPulseDrawing';
import styles from './NetworkPulse.scss';

const RANKING_WIDTH = { ink: 12.5, dry: 10.5 };
const ENDORSER_WIDTH = 11;
// The new marks' ink-in reveal runs left to right over this long.
const REVEAL_MS = 520;
const THROUGHPUT = { thickness: 14, seed: 41 };
const PROPAGATION = { thickness: 6.5, seed: 61 };
// The end of every stroke re-wets at each new block, row after row.
const REWET_STAGGER_MS = 140;

const LEVEL_PIGMENT: Record<PropagationLevel, string> = {
  on: PIGMENT.ink,
  below: PIGMENT.ochre,
  well: PIGMENT.error,
};

const brushKind = ({ block }: DrawnMark): Exclude<BrushKind, 'bar'> => {
  if (!block) return 'eb';
  return block.kind === 'empty' ? 'dry' : 'ink';
};

const strokeSpec = (mark: DrawnMark) => {
  const kind = brushKind(mark);
  return {
    key: mark.key,
    kind,
    len: mark.len,
    width: kind === 'eb' ? ENDORSER_WIDTH : RANKING_WIDTH[kind],
    seed: mark.blockNum * 7 + (kind === 'eb' ? 5 : 3),
  };
};

type WashProps = {
  marks: Array<WashMark>;
  lifts: Array<WashLift>;
};

// Ranking blocks as ink strokes rising from the line, each certified endorser
// block as an indigo stroke hanging from it, and the wash behind both.
class BrushTimelineArt implements TimelineArt {
  // The geometry of the marks in view, carried from one layout to the next
  // for the marks that stay.
  _geometry = new Map<string, MarkGeometry>();
  _marks: Array<DrawnMark> | null = null;
  _washArgs: Array<unknown> = [];
  _wash: WashProps = { marks: [], lifts: [] };

  backdropDimmed = WASH.hover;

  // Strokes let one another show through, so they lie as they came.
  paintOrder = <Mark extends DrawnMark>(marks: Array<Mark>) => marks;

  _getGeometry({ marks, ranking, endorser }: TimelineFrame) {
    if (marks !== this._marks) {
      this._marks = marks;
      // The height each register's wash may reach: short of the limit line
      // above, and just past the axis below.
      this._geometry = markGeometry(this._geometry, marks.map(strokeSpec), {
        ranking: ranking - 2,
        endorser: endorser + 2,
      });
    }
    return this._geometry;
  }

  // The wash's marks and lifts change only with the layout and the new
  // marks, so the wash is not drawn again on hover or as times tick.
  _getWash(frame: TimelineFrame): WashProps {
    const { marks, fresh, base } = frame;
    const args = [marks, fresh];
    if (args.every((arg, i) => arg === this._washArgs[i])) return this._wash;
    this._washArgs = args;
    const geometry = this._getGeometry(frame);
    this._wash = {
      marks: marks.map((mark) => ({
        key: mark.key,
        kind: brushKind(mark),
        x: mark.x,
        len: mark.len,
        lean: geometry.get(mark.key).lean,
        shape: geometry.get(mark.key).wash,
        isFresh: fresh.has(mark.key),
      })),
      lifts: marks.map(({ key, block, x }) => ({
        key,
        x,
        y: block ? base : base + 1,
        d: geometry.get(key).outline,
      })),
    };
    return this._wash;
  }

  backdrop = (frame: TimelineFrame) => {
    const { id, width, height, base, fixedX } = frame;
    const wash = this._getWash(frame);
    return (
      <NetworkPulseWashLayer
        idPrefix={`${id}wash`}
        width={width}
        height={height}
        base={base}
        // The texture tiles are anchored to a fixed moment, so the texture
        // under a mark moves with it.
        phase={washTilePhase(fixedX)}
        marks={wash.marks}
        lifts={wash.lifts}
      />
    );
  };

  defs = ({ id }: TimelineFrame) => (
    <>
      <StrokeGradient
        id={`${id}InkUp`}
        pigment={PIGMENT.ink}
        direction="up"
        stops={STOPS.rising}
      />
      <StrokeGradient
        id={`${id}IndigoDown`}
        pigment={PIGMENT.indigo}
        direction="down"
        stops={STOPS.hanging}
      />
    </>
  );

  mark = (mark: DrawnMark, frame: TimelineFrame) => {
    const { id, base, width } = frame;
    const kind = brushKind(mark);
    const { brush } = this._getGeometry(frame).get(mark.key);
    let paint: string | undefined = `url(#${id}InkUp)`;
    if (kind === 'eb') paint = `url(#${id}IndigoDown)`;
    else if (kind === 'dry') paint = undefined;
    const delay = { '--d': `${Math.round((mark.x / width) * REVEAL_MS)}ms` };
    return (
      <g
        className={classNames(
          styles.ink,
          mark.block && mark.block.kind === 'unknown' && styles.unknown
        )}
        style={delay as React.CSSProperties}
      >
        <g
          transform={`translate(${round2(mark.x)} ${
            kind === 'eb' ? base + 1 : base
          })`}
        >
          <BrushStroke mark={brush} paint={paint} isIndigo={kind === 'eb'} />
        </g>
      </g>
    );
  };
}

// A dry track: what a bar shows where nothing is measured.
function DryTrack({ from, to, y }: { from: number; to: number; y: number }) {
  return <path className={styles.dryTrack} d={`M${round2(from)} ${y}H${to}`} />;
}

function BrushThroughputBar({
  id,
  width,
  x,
  middle,
  length,
}: ThroughputBarProps) {
  const { thickness, seed } = THROUGHPUT;
  // The dry track runs on from the end of the stroke, so it never shows
  // through the stroke's lift.
  const trackFrom = length != null ? x + length + 5 : x;
  return (
    <>
      <defs>
        <StrokeGradient
          id={`${id}InkRight`}
          pigment={PIGMENT.ink}
          direction="right"
          stops={STOPS.lying}
        />
      </defs>
      {trackFrom < width - 8 && (
        <DryTrack from={trackFrom} to={width - 4} y={middle} />
      )}
      {length != null && (
        <g className={styles.mark}>
          <BrushStroke
            mark={barMark(x, middle, length, thickness, seed)}
            paint={`url(#${id}InkRight)`}
          />
        </g>
      )}
    </>
  );
}

// When the level changes, the stroke is brushed again in its new pigment over
// the old one as it fades; at each new block the strokes re-wet.
function BrushPropagationBar({
  id: idPrefix,
  width,
  x,
  middle,
  index,
  length,
  level,
  previous,
  readingAt,
  newBlockAt,
}: PropagationBarProps) {
  if (length == null) return <DryTrack from={x} to={width - 3} y={middle} />;
  const { thickness } = PROPAGATION;
  const seed = PROPAGATION.seed + index;
  const id = (name: string) => `${idPrefix}${name}`;
  return (
    <>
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
            style={{ stopColor: LEVEL_PIGMENT[level], stopOpacity: 0 }}
          />
          <stop
            offset="1"
            style={{ stopColor: LEVEL_PIGMENT[level], stopOpacity: 0.55 }}
          />
        </linearGradient>
        {previous && (
          <clipPath id={id('reveal')}>
            <rect
              key={readingAt}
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
      {previous && (
        <g
          key={`ghost${readingAt}`}
          className={classNames(styles.mark, styles.ghost)}
        >
          <BrushStroke
            mark={barMark(x, middle, previous.length, thickness, seed)}
            paint={`url(#${id(previous.level)})`}
          />
        </g>
      )}
      <g
        key={previous ? `stroke${readingAt}` : 'stroke'}
        className={styles.mark}
        clipPath={previous ? `url(#${id('reveal')})` : undefined}
      >
        <BrushStroke
          mark={barMark(x, middle, length, thickness, seed)}
          paint={`url(#${id(level)})`}
        />
      </g>
      {newBlockAt != null && (
        <path
          key={`rewet${newBlockAt}`}
          className={styles.rewet}
          style={
            {
              fill: `url(#${id('wet')})`,
              '--wd': `${index * REWET_STAGGER_MS}ms`,
            } as React.CSSProperties
          }
          d={barOutline(x, middle, length, thickness, seed)}
        />
      )}
    </>
  );
}

function BrushPendingGlyph() {
  return <DryTrack from={2} to={24} y={6} />;
}

// The Dojo themes' drawing: brush strokes over a watercolor wash, and the
// latest block on a pressed seal.
export const brushDrawing: PulseDrawing = {
  className: styles.brush,
  badgeIcon,
  hasWash: true,
  timelineArt: () => new BrushTimelineArt(),
  LegendGlyph: BrushLegendGlyph,
  HatchedGlyph: null,
  PendingGlyph: BrushPendingGlyph,
  ThroughputBar: BrushThroughputBar,
  PropagationBar: BrushPropagationBar,
};
