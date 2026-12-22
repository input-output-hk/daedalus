import type { ReactNode } from 'react';
import { isDojoTheme } from '../../themes';
import type { PropagationLevel, PulseBlock } from '../../utils/networkPulse';
import { brushDrawing } from './NetworkPulseBrushDrawing';
import { cleanDrawing } from './NetworkPulseCleanDrawing';

// How the network pulse is drawn. The page lays out its marks, scales, labels
// and tooltips the same way in every theme; a drawing only gives the marks
// their look.

export type LegendKind = 'withTransactions' | 'empty' | 'endorser';

// A mark on the blocks timeline: a ranking block rising from the line, or a
// certified endorser block (`block` null) hanging from it.
export type DrawnMark = {
  key: string;
  x: number;
  len: number;
  blockNum: number;
  block: PulseBlock | null;
};

export type TimelineFrame = {
  // The prefix of the frame's SVG ids.
  id: string;
  width: number;
  height: number;
  // The line both registers stand on, and each register's height.
  base: number;
  ranking: number;
  endorser: number;
  marks: Array<DrawnMark>;
  // The marks that arrived with the latest reading.
  fresh: Set<string>;
  // Where a fixed moment stands on the time axis.
  fixedX: number;
};

// One timeline's drawing, which may keep what it built for the marks in view.
export type TimelineArt = {
  // Drawn behind the timeline, moving with it.
  backdrop: ((frame: TimelineFrame) => ReactNode) | null;
  // The opacity of the backdrop while a mark is described.
  backdropDimmed: number;
  defs: (frame: TimelineFrame) => ReactNode;
  // The order a register's marks are painted in, given in time order.
  paintOrder: <Mark extends DrawnMark>(marks: Array<Mark>) => Array<Mark>;
  mark: (mark: DrawnMark, frame: TimelineFrame) => ReactNode;
};

type Bar = {
  id: string;
  width: number;
  x: number;
  middle: number;
};

export type ThroughputBarProps = Bar & {
  // The measured bar's length; null before anything is measured.
  length: number | null;
};

export type PropagationBarProps = Bar & {
  index: number;
  // The bar's length; null while the node has not reported the share.
  length: number | null;
  level: PropagationLevel;
  // The row's previous bar, when its level changed at this reading.
  previous: { level: PropagationLevel; length: number } | null;
  readingAt: number;
  // The reading a new block arrived at, until the next one.
  newBlockAt: number | null;
};

export type PulseDrawing = {
  // The page's class, which carries the drawing's colors.
  className: string;
  // The sidebar badge that opens the page.
  badgeIcon: string;
  // Whether a wash lies behind the timeline, which its popover explains.
  hasWash: boolean;
  timelineArt: () => TimelineArt;
  // Contents of a 16 by 22 box and of a 26 by 12 one.
  LegendGlyph: React.ComponentType<{ kind: LegendKind }>;
  // The legend's glyph for a block whose contents are not known, hatched;
  // null in a drawing that does not hatch them, whose legend leaves it out.
  HatchedGlyph: React.ComponentType | null;
  PendingGlyph: React.ComponentType;
  // Contents of a bar's svg, under its line and labels.
  ThroughputBar: React.ComponentType<ThroughputBarProps>;
  PropagationBar: React.ComponentType<PropagationBarProps>;
};

// The one place the drawing is chosen: brush strokes and a wash in the Dojo
// themes, plain bars in every other.
export const pulseDrawing = (theme: string): PulseDrawing =>
  isDojoTheme(theme) ? brushDrawing : cleanDrawing;
