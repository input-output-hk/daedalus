import React, { useState } from 'react';
import type { PropagationLevel, PulseBlock } from '../../utils/networkPulse';
import badgeIcon from '../../assets/images/sidebar/network-pulse-bars-ic.inline.svg';
import { pulseIdPrefix } from './NetworkPulseMeasured';
import type {
  DrawnMark,
  LegendKind,
  PropagationBarProps,
  PulseDrawing,
  ThroughputBarProps,
  TimelineArt,
  TimelineFrame,
} from './networkPulseDrawing';
import styles from './NetworkPulse.scss';

const BLOCK_WIDTH = 10;
const THROUGHPUT_THICKNESS = 14;
const PROPAGATION_THICKNESS = 8;
// The shortest bar drawn for a value above zero.
const MIN_LENGTH = 2;

type Box = { x: number; y: number; width: number; height: number };

// A box with a 2 px outline inside its edges.
function Outlined({ box, className }: { box: Box; className: string }) {
  return (
    <rect
      className={className}
      x={box.x + 1}
      y={box.y + 1}
      width={box.width - 2}
      height={box.height - 2}
    />
  );
}

// A ranking block by kind, told apart by its fill as well as its shade: solid
// with transactions applied, a pale box when empty, and hatched when what it
// applied is not known.
function RankingBar({
  kind,
  box,
  hatch,
}: {
  kind: PulseBlock['kind'];
  box: Box;
  hatch?: string;
}) {
  if (kind === 'empty')
    return <Outlined box={box} className={styles.flatEmpty} />;
  if (kind === 'unknown')
    return (
      <>
        <rect {...box} style={{ fill: hatch }} />
        <Outlined box={box} className={styles.flatUnknown} />
      </>
    );
  return <rect className={styles.flatRanking} {...box} />;
}

function Hatch({ id }: { id: string }) {
  return (
    <pattern
      id={id}
      width="5"
      height="5"
      patternUnits="userSpaceOnUse"
      patternTransform="rotate(45)"
    >
      <rect className={styles.flatRanking} width="2.5" height="5" />
    </pattern>
  );
}

// Every bar stands on whole pixels, so its edges are crisp. Behind each lies
// a box of the sheet's color, 1 px larger at its sides and tip, so bars that
// overlap stay apart.
const timelineArt: TimelineArt = {
  backdrop: null,
  backdropDimmed: 1,
  // Shorter bars over taller ones, so a taller neighbor never hides one.
  paintOrder: (marks) => [...marks].sort((a, b) => b.len - a.len),
  defs: ({ id }: TimelineFrame) => <Hatch id={`${id}unknown`} />,
  mark: ({ x, len, block }: DrawnMark, { id, base }: TimelineFrame) => {
    const height = Math.max(MIN_LENGTH, Math.round(len));
    const box = {
      x: Math.round(x - BLOCK_WIDTH / 2),
      y: block ? base - height : base + 1,
      width: BLOCK_WIDTH,
      height,
    };
    return (
      <g className={styles.flat}>
        <rect
          className={styles.flatGap}
          x={box.x - 1}
          y={block ? box.y - 1 : box.y}
          width={box.width + 2}
          height={box.height + 1}
        />
        {block ? (
          <RankingBar
            kind={block.kind}
            box={box}
            hatch={`url(#${id}unknown)`}
          />
        ) : (
          <rect className={styles.flatEndorser} {...box} />
        )}
      </g>
    );
  },
};

const GLYPH_BOX = { x: 3, y: 4, width: BLOCK_WIDTH, height: 15 };

function CleanLegendGlyph({ kind }: { kind: LegendKind }) {
  if (kind === 'endorser')
    return <rect className={styles.flatEndorser} {...GLYPH_BOX} />;
  return (
    <RankingBar kind={kind === 'empty' ? 'empty' : 'own'} box={GLYPH_BOX} />
  );
}

function CleanHatchedGlyph() {
  const [id] = useState(pulseIdPrefix);
  return (
    <>
      <defs>
        <Hatch id={id} />
      </defs>
      <RankingBar kind="unknown" box={GLYPH_BOX} hatch={`url(#${id})`} />
    </>
  );
}

function Pending({ from, to, y }: { from: number; to: number; y: number }) {
  return (
    <line className={styles.flatPending} x1={from} x2={to} y1={y} y2={y} />
  );
}

function CleanPendingGlyph() {
  return <Pending from={2} to={24} y={6.5} />;
}

// A bar on a pale track the length of its scale.
function CleanBar({
  x,
  middle,
  thickness,
  full,
  length,
  className,
}: {
  x: number;
  middle: number;
  thickness: number;
  full: number;
  length: number;
  className: string;
}) {
  const place = { x, y: middle - thickness / 2, height: thickness };
  return (
    <>
      <rect className={styles.flatTrack} {...place} width={full} />
      {length > 0 && (
        <rect
          className={className}
          {...place}
          width={Math.max(MIN_LENGTH, Math.round(length))}
        />
      )}
    </>
  );
}

function CleanThroughputBar({ width, x, middle, length }: ThroughputBarProps) {
  return (
    <CleanBar
      x={x}
      middle={middle}
      thickness={THROUGHPUT_THICKNESS}
      full={Math.max(0, width - 8 - x)}
      length={length || 0}
      className={styles.flatRanking}
    />
  );
}

const LEVEL_CLASS: Record<PropagationLevel, string> = {
  on: styles.flatOn,
  below: styles.flatBelow,
  well: styles.flatWell,
};

function CleanPropagationBar({
  width,
  x,
  middle,
  length,
  level,
}: PropagationBarProps) {
  if (length == null)
    return <Pending from={x} to={width - 3} y={middle + 0.5} />;
  return (
    <CleanBar
      x={x}
      middle={middle}
      thickness={PROPAGATION_THICKNESS}
      full={Math.max(0, width - 2 * x)}
      length={length}
      className={LEVEL_CLASS[level]}
    />
  );
}

// Every other theme's drawing: flat bars in the theme's own colors.
export const cleanDrawing: PulseDrawing = {
  className: styles.clean,
  badgeIcon,
  hasWash: false,
  timelineArt: () => timelineArt,
  LegendGlyph: CleanLegendGlyph,
  HatchedGlyph: CleanHatchedGlyph,
  PendingGlyph: CleanPendingGlyph,
  ThroughputBar: CleanThroughputBar,
  PropagationBar: CleanPropagationBar,
};
