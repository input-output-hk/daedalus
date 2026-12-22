import { curveThrough, mulberry32, round2 } from './networkPulseBrush';
import type { BrushPoint } from './networkPulseBrush';

// The watercolour wash behind the timeline's strokes, as SVG path data. It
// follows the marks and measures nothing. Each mark's wash is a pool at its
// foot, which dries to a hard edge, and a bloom above it, which dries soft;
// every number in them comes from the mark's own seed.

export type WashKind = 'ink' | 'dry' | 'eb';

// The wash's strength, every number of it in one place. Both themes use the
// same values.
export const WASH = {
  // The layer opacity of each register's pools and blooms.
  inkPool: 0.28,
  inkBloom: 0.27,
  indigoPool: 0.34,
  indigoBloom: 0.31,
  // The pigment's fill inside a layer, and of the smaller pool inside a pool.
  fill: 0.55,
  innerPool: 0.4,
  // Each mark's own strength, from its seed: the lowest and the range above
  // it, for an empty block and for every other mark.
  emptyStrength: { from: 0.7, range: 0.12 },
  loadedStrength: { from: 0.82, range: 0.18 },
  // The wash's opacity while a mark is hovered or focused.
  hover: 0.45,
  // How far pools and blooms reach past the line, whether each register's
  // wash is clipped at the line, and how far under the limit line a ranking
  // block's bloom stops.
  sink: 7,
  clipAtLine: true,
  bloomHeadroom: 8,
  // The lift round each stroke: its outline widened by this stroke width
  // and blurred.
  liftWidth: 7.4,
  liftBlur: 1.8,
};

export type WashShape = {
  pool: string;
  // A smaller pool inside the first, where pigment settled; not every mark
  // has one.
  innerPool: string | null;
  bloom: string;
  // The mark's own strength, in its kind's range in `WASH`.
  opacity: number;
};

const gauss = (r: () => number) => r() + r() + r() - 1.5;

// A closed mound standing on the line: x across from the foot's centre (dx),
// y up from the line. Its outline is roughened by seeded midpoint
// displacement and smoothed, so its edge wanders in rounded lobes.
export const moundPath = (
  w: number,
  h: number,
  seed: number,
  dx: number,
  rounds: number,
  sink: number = WASH.sink
): string => {
  const r = mulberry32(seed);
  const lean = (r() - 0.5) * w * 0.3;
  const bulge = 0.06 + r() * 0.16;
  const phase = [r() * 6.283, r() * 6.283, r() * 6.283];
  const amp = [0.05 + r() * 0.07, 0.03 + r() * 0.05, 0.015 + r() * 0.02];
  const n = 10;
  let points: Array<BrushPoint> = [];
  for (let i = 0; i <= n; i++) {
    const th = Math.PI * (1 - i / n);
    const s = Math.sin(th);
    const c = Math.cos(th);
    const lobe =
      1 +
      amp[0] * Math.sin(2 * th + phase[0]) +
      amp[1] * Math.sin(3 * th + phase[1]) +
      amp[2] * Math.sin(5 * th + phase[2]);
    points.push([
      dx + (w / 2) * c * (1 + bulge * s) * lobe + lean * s * s,
      sink - (h + sink) * s ** 0.8 * lobe,
    ]);
  }
  let a = 0.13;
  for (let k = 0; k < rounds; k++) {
    const out: Array<BrushPoint> = [points[0]];
    for (let i = 0; i < points.length - 1; i++) {
      const p = points[i];
      const q = points[i + 1];
      const ex = q[0] - p[0];
      const ey = q[1] - p[1];
      const len = Math.hypot(ex, ey) || 1;
      const g = gauss(r) * a * len;
      out.push(
        [
          (p[0] + q[0]) / 2 - (ey / len) * g,
          (p[1] + q[1]) / 2 + (ex / len) * g,
        ],
        q
      );
    }
    points = out;
    a *= 0.6;
  }
  const left = points[0];
  const right = points[points.length - 1];
  const foot = [1, 2, 3]
    .map(
      (j) =>
        `L${round2(right[0] + ((left[0] - right[0]) * j) / 4)} ${round2(
          sink + gauss(r) * 0.6
        )}`
    )
    .join('');
  return `M${round2(left[0])} ${round2(left[1])}${curveThrough(
    points
  )}${foot}Z`;
};

// One mark's wash, in the mark's own coordinates (rising from the line; the
// view mirrors an endorser stroke's). `len` is the stroke's length and `room`
// the height the wash may reach, short of the limit line or the axis. An
// empty block's wash is smaller and paler.
export const washShape = (
  kind: WashKind,
  len: number,
  seed: number,
  room: number
): WashShape => {
  const { sink, bloomHeadroom } = WASH;
  const r = mulberry32(seed * 13 + 5);
  const isDry = kind === 'dry';
  const { from, range } = isDry ? WASH.emptyStrength : WASH.loadedStrength;
  const w = isDry ? 27 + r() * 11 : 36 + r() * 16 + len * 0.06;
  const opacity = Number(round2(from + r() * range));
  const poolH = Math.min(room, (isDry ? 7 : 9) + len * (0.2 + r() * 0.12));
  const bloomH = Math.min(
    room - (kind === 'eb' ? 0 : bloomHeadroom),
    len * (0.86 + r() * 0.2) + 4
  );
  const s1 = (seed * 31 + 7) >>> 0;
  const off = (r() - 0.5) * w * 0.26;
  const pool = moundPath(w * (1.2 + r() * 0.25), poolH, s1, off, 2, sink);
  let innerPool: string | null = null;
  if (r() < 0.6) {
    const innerW = w * (0.45 + r() * 0.2);
    const innerH = poolH * (0.45 + r() * 0.3);
    innerPool = moundPath(
      innerW,
      innerH,
      s1 + 2,
      off + (r() - 0.5) * w * 0.3,
      2,
      sink
    );
  }
  const bloomW = w * (0.72 + r() * 0.16);
  const bloom = moundPath(
    bloomW,
    bloomH,
    s1 + 1,
    off * 0.5 + (r() - 0.5) * 6,
    2,
    sink
  );
  return { pool, innerPool, bloom, opacity };
};

// The shear that leans a wash with its stroke: the top moves by the stroke's
// lean. In degrees, for `skewX`.
export const washSkew = (lean: number, len: number): number =>
  len > 0 ? (Math.atan(-lean / len) * 180) / Math.PI : 0;

// The texture tiles are anchored to a fixed moment, so the texture under a
// mark moves with it: the tile's offset is that moment's x position, modulo
// the tile.
export const WASH_TILE_SIZE = 256;

export const washTilePhase = (xOfFixedMoment: number): number =>
  ((xOfFixedMoment % WASH_TILE_SIZE) + WASH_TILE_SIZE) % WASH_TILE_SIZE;
