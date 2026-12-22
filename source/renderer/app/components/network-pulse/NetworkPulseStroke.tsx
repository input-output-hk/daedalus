import React, { memo } from 'react';
import classNames from 'classnames';
import { bristleMark, gesture, standing } from './networkPulseBrush';
import type { BrushMark } from './networkPulseBrush';
import type { LegendKind } from './networkPulseDrawing';
import styles from './NetworkPulse.scss';

// The pigments the strokes are painted in, as theme tokens set on the page.
export const PIGMENT = {
  ink: 'var(--pulse-ink)',
  indigo: 'var(--pulse-accent)',
  ochre: 'var(--pulse-warning)',
  error: 'var(--pulse-error)',
};

type Stop = [number, number];

// A gradient along a stroke: full strength where the brush lands, thinning
// as it empties.
export function StrokeGradient({
  id,
  pigment,
  direction,
  stops,
}: {
  id: string;
  pigment: string;
  direction: 'up' | 'down' | 'right';
  stops: Array<Stop>;
}) {
  return (
    <linearGradient
      id={id}
      x1="0"
      y1={direction === 'up' ? '1' : '0'}
      x2={direction === 'right' ? '1' : '0'}
      y2={direction === 'down' ? '1' : '0'}
    >
      {stops.map(([offset, opacity]) => (
        <stop
          key={offset}
          offset={offset}
          style={{ stopColor: pigment, stopOpacity: opacity }}
        />
      ))}
    </linearGradient>
  );
}

// The ink thins further as the brush empties than indigo, the lighter
// pigment. A bar's lift keeps more, and ochre, the lightest pigment on paper,
// most, so its end stays at 3:1 against the sheet.
export const STOPS: Record<string, Array<Stop>> = {
  rising: [
    [0, 1],
    [0.3, 0.93],
    [1, 0.66],
  ],
  hanging: [
    [0, 1],
    [0.3, 0.95],
    [1, 0.8],
  ],
  lying: [
    [0, 1],
    [0.7, 0.92],
    [1, 0.72],
  ],
  lyingOchre: [
    [0, 1],
    [0.7, 0.92],
    [1, 0.94],
  ],
};

// A brush stroke's hairs, painted, with its wet edge behind a loaded stroke.
export function BrushStroke({
  mark,
  paint,
  isIndigo = false,
}: {
  mark: BrushMark;
  paint?: string;
  isIndigo?: boolean;
}) {
  return (
    <>
      {mark.wet != null && (
        <path
          className={classNames(styles.wet, isIndigo && styles.wetIndigo)}
          d={mark.wet}
        />
      )}
      <g
        className={paint ? styles.body : styles.dryBristle}
        style={paint ? { fill: paint } : undefined}
      >
        {mark.hairs.map((hair) => (
          <path key={hair.d} opacity={hair.opacity} d={hair.d} />
        ))}
      </g>
    </>
  );
}

// The legend's strokes, one of each kind as it appears on the timeline.
const glyphMark = (kind: LegendKind): BrushMark => {
  if (kind === 'empty')
    return bristleMark(gesture('dry', 13, 8, 5), standing(8, 19, -1));
  if (kind === 'endorser')
    return bristleMark(gesture('eb', 17, 8, 9), standing(8, 3, 1));
  return bristleMark(gesture('ink', 16, 8, 3), standing(8, 19, -1));
};
const GLYPH_PAINT: Record<LegendKind, string | undefined> = {
  withTransactions: PIGMENT.ink,
  empty: undefined,
  endorser: PIGMENT.indigo,
};

export const BrushLegendGlyph = memo(({ kind }: { kind: LegendKind }) => (
  <BrushStroke
    mark={glyphMark(kind)}
    paint={GLYPH_PAINT[kind]}
    isIndigo={kind === 'endorser'}
  />
));
