import React, { Component, createRef } from 'react';
import type { ReactNode } from 'react';
import classNames from 'classnames';
import { bristleMark, gesture, standing } from './networkPulseBrush';
import type { BrushMark } from './networkPulseBrush';
import styles from './NetworkPulse.scss';

// SVG ids (gradients, clip paths, filters, masks) must be unique in the
// document, so each instance takes its own prefix.
let nextId = 0;
export const pulseIdPrefix = (): string => {
  nextId += 1;
  return `networkPulse${nextId}`;
};

// The pigments the strokes are painted in, as theme tokens set on the page.
export const PIGMENT = {
  ink: 'var(--pulse-ink)',
  indigo: 'var(--pulse-indigo)',
  ochre: 'var(--pulse-ochre)',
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

type MeasuredProps = {
  className?: string;
  // The width to draw at until the element has been measured.
  defaultWidth: number;
  children: (width: number) => ReactNode;
};

type MeasuredState = {
  width: number;
};

// Strokes are drawn at the pixel width of their element, so text in them
// keeps its size; the width is measured and kept in state.
export class Measured extends Component<MeasuredProps, MeasuredState> {
  state = { width: this.props.defaultWidth };
  _element = createRef<HTMLDivElement>();
  _observer: ResizeObserver | null = null;

  componentDidMount() {
    this._measure();
    if (typeof ResizeObserver !== 'undefined' && this._element.current) {
      this._observer = new ResizeObserver(this._measure);
      this._observer.observe(this._element.current);
    } else window.addEventListener('resize', this._measure);
  }

  componentWillUnmount() {
    if (this._observer) this._observer.disconnect();
    else window.removeEventListener('resize', this._measure);
  }

  _measure = () => {
    const element = this._element.current;
    const width = element ? element.clientWidth : 0;
    if (width > 0 && width !== this.state.width) this.setState({ width });
  };

  render() {
    const { className, children } = this.props;
    return (
      <div className={className} ref={this._element}>
        {children(this.state.width)}
      </div>
    );
  }
}

const GLYPHS = {
  loaded: bristleMark(gesture('ink', 16, 8, 3), standing(8, 19, -1)),
  empty: bristleMark(gesture('dry', 13, 8, 5), standing(8, 19, -1)),
  endorser: bristleMark(gesture('eb', 17, 8, 9), standing(8, 3, 1)),
};
const GLYPH_PAINT = {
  loaded: PIGMENT.ink,
  empty: undefined,
  endorser: PIGMENT.indigo,
};

// The legend's strokes, one of each kind as it appears on the timeline.
export function LegendGlyph({ kind }: { kind: keyof typeof GLYPHS }) {
  return (
    <svg
      width="16"
      height="22"
      viewBox="0 0 16 22"
      className={styles.glyph}
      aria-hidden="true"
      focusable="false"
    >
      <BrushStroke
        mark={GLYPHS[kind]}
        paint={GLYPH_PAINT[kind]}
        isIndigo={kind === 'endorser'}
      />
    </svg>
  );
}

// A dry track: what a propagation row shows while the node has not yet
// reported its shares.
export function PendingGlyph() {
  return (
    <svg
      width="26"
      height="12"
      viewBox="0 0 26 12"
      aria-hidden="true"
      focusable="false"
    >
      <path className={styles.dryTrack} d="M2 6H24" />
    </svg>
  );
}
