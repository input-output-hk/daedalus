// Brush strokes for the network pulse, as SVG path data. A stroke is one
// gesture of the hand laid down hair by hair. Every function here is pure and
// seeded: the same arguments always give the same shape, so a block keeps its
// shape from one reading to the next.

// A point along a stroke: u runs from the landing (0) to the lift (its
// length), v across it.
export type BrushPoint = [number, number];
export type BrushMap = (point: BrushPoint) => BrushPoint;

// What the stroke is: `ink`, a ranking block with transactions applied;
// `dry`, an empty block; `eb`, an endorser block, which tapers to a tip; and
// `bar`, laid on its side for the throughput and propagation strokes.
export type BrushKind = 'ink' | 'dry' | 'eb' | 'bar';

export type BrushHair = {
  d: string;
  opacity: number;
};

export type BrushMark = {
  hairs: Array<BrushHair>;
  // The gesture's clean outline, drawn faintly round a loaded stroke as its
  // wet edge; null for an empty block and a bar.
  wet: string | null;
};

// A seeded pseudo-random source returning numbers in [0, 1).
export const mulberry32 = (seed: number): (() => number) => {
  let a = seed;
  return () => {
    a |= 0;
    a = (a + 0x6d2b79f5) | 0;
    let t = Math.imul(a ^ (a >>> 15), 1 | a);
    t ^= t + Math.imul(t ^ (t >>> 7), 61 | t);
    return ((t ^ (t >>> 14)) >>> 0) / 4294967296;
  };
};

// Coordinates rounded to 0.01 and 0.1 px.
export const round2 = (n: number): string =>
  (Math.round(n * 100) / 100).toString();
const round1 = (n: number): string => (Math.round(n * 10) / 10).toString();

export const smooth = (a: number, b: number, t: number): number => {
  const x = Math.min(1, Math.max(0, (t - a) / (b - a)));
  return x * x * (3 - 2 * x);
};

// A smooth curve through the points, as cubic segments that continue a path
// already at the first point.
export const curveThrough = (
  points: Array<BrushPoint>,
  format: (n: number) => string = round2
): string => {
  let d = '';
  for (let i = 0; i < points.length - 1; i++) {
    const p0 = points[i - 1] || points[i];
    const p1 = points[i];
    const p2 = points[i + 1];
    const p3 = points[i + 2] || p2;
    d +=
      `C${format(p1[0] + (p2[0] - p0[0]) / 6)} ${format(
        p1[1] + (p2[1] - p0[1]) / 6
      )} ` +
      `${format(p2[0] - (p3[0] - p1[0]) / 6)} ${format(
        p2[1] - (p3[1] - p1[1]) / 6
      )} ` +
      `${format(p2[0])} ${format(p2[1])}`;
  }
  return d;
};

// Where a stroke stands: rising from the line or hanging from it, in the
// mark's own coordinates; the view places it with a translate.
export const ORIENT: Record<'up' | 'down', BrushMap> = {
  up: ([u, v]) => [v, -u],
  down: ([u, v]) => [v, u],
};

// A stroke rising (`direction` -1) or hanging (1) from (x, base).
export const standing =
  (x: number, base: number, direction: number): BrushMap =>
  ([u, v]) => [x + v, base + direction * u];

// A stroke lying from (x0, middle) to the right.
export const lying =
  (x0: number, middle: number): BrushMap =>
  ([u, v]) => [x0 + u, middle + v];

export type Gesture = {
  kind: BrushKind;
  len: number;
  w: number;
  // The side the brush came from, -1 or 1.
  side: number;
  lean: number;
  centre: (t: number) => number;
  // The half-width on side s (-1 or 1) of the centre line at t = u / len.
  half: (t: number, s: number) => number;
  // Where the press ends, where it is released, and where the lift begins.
  tH: number;
  tR: number;
  tL: number;
  // How far the landing pushes past u = 0, and the end's slant.
  press: number;
  endSlant: number;
  // The seed for the hairs and the outline's grain.
  rs: number;
};

// What the hand does. The brush lands and presses, so the head is wider and
// lopsided toward the side it came from, and it crosses the line by its own
// amount. It carries with a lean and a bow of its own, thinning as the brush
// empties, and lifts, the drying edge leaving the paper first. An endorser
// stroke hooks toward its side and tapers to a tip.
export const gesture = (
  kind: BrushKind,
  len: number,
  w0: number,
  seed: number
): Gesture => {
  const r = mulberry32(Math.imul(seed | 0, 0x9e3779b1) ^ 0x5bd1e995);
  const isBar = kind === 'bar';
  const isEb = kind === 'eb';
  const isDry = kind === 'dry';
  const w =
    w0 * (isBar ? 1 : 0.92 + 0.2 * Math.min(1, len / 100)) * (0.95 + r() * 0.1);
  const side = r() < 0.5 ? -1 : 1;
  const lean = isBar
    ? 0
    : (r() * 2 - 1) * Math.min(4.5, len * (0.025 + 0.03 * r()));
  const bow =
    (r() * 2 - 1) *
    (isBar ? Math.min(0.6, len * 0.003) : Math.min(2.2, 0.5 + len * 0.022));
  const hook = isEb ? side * (0.08 + r() * 0.12) * w : 0;
  const centre = (t: number) =>
    lean * t * (0.3 + 0.7 * t) +
    bow * Math.sin(Math.PI * t) +
    hook * smooth(0.7, 1, t) ** 2;
  // Pressure: a short press as the brush lands, released within about a
  // brush width, then a steady thinning as the brush empties, and the lift.
  const headLen = Math.min(len * 0.22, w * (0.45 + r() * 0.25));
  const relLen = Math.min(len * 0.25, w * (0.6 + r() * 0.3));
  const liftLen = isEb
    ? len * (0.32 + r() * 0.08)
    : Math.min(len * 0.45, w * 1.0 + len * 0.1);
  const tH = headLen / len;
  const tR = Math.min(0.6, (headLen + relLen) / len);
  const tL = Math.max(tR + 0.05, 1 - liftLen / len);
  const headK = 1.04 + r() * 0.08;
  const bodyK0 = 0.95 + r() * 0.04;
  const bodyK1 = 0.86 + r() * 0.06;
  // The ink thins to this share of the width at the lift.
  let endK = 0.6;
  if (isEb) endK = 0.16;
  else if (!isDry) endK = 0.6 + r() * 0.12;
  const pressure = (t: number) => {
    if (t <= tH)
      return 0.74 + (headK - 0.74) * Math.sin(((t / tH) * Math.PI) / 2);
    if (t <= tR) return headK + (bodyK0 - headK) * smooth(tH, tR, t);
    if (t <= tL) return bodyK0 + (bodyK1 - bodyK0) * ((t - tR) / (tL - tR));
    const s = (t - tL) / Math.max(1e-6, 1 - tL);
    return bodyK1 - (bodyK1 - endK) * s ** (isEb ? 1.4 : 1.7);
  };
  // The knob: the press bulges on the side the brush came from only.
  const knob = 0.07 + r() * 0.09;
  const bump = (t: number) =>
    Math.exp(-(((t - tH * 0.7) / (tH * 0.6 + 1e-6)) ** 2));
  const phase = [r() * 6.28, r() * 6.28, r() * 6.28, r() * 6.28];
  const wobble = (t: number, k: number) =>
    Math.min(1, pressure(t)) *
    (0.28 * Math.sin((t * len) / 10.5 + phase[k]) +
      0.14 * Math.sin((t * len) / 3.9 + phase[k + 2]));
  const half = (t: number, s: number) =>
    Math.max(
      0.18,
      (w / 2) * pressure(t) * (1 + (s === side ? knob : 0) * bump(t)) +
        wobble(t, s < 0 ? 0 : 1)
    );
  const press = isEb ? 0.5 + r() * 0.9 : 1 + r() * 1.6;
  const endSlant = isEb ? 0 : (0.3 + r() * 0.4) * w * endK;
  return {
    kind,
    len,
    w,
    side,
    lean,
    centre,
    half,
    tH,
    tR,
    tL,
    press,
    endSlant,
    rs: (Math.imul(seed | 0, 0x85ebca6b) ^ 0xc2b2ae35) >>> 0,
  };
};

// Sample points along a gesture: closely at the head and the lift, where the
// shape changes, and about every 3 px along the body. An empty block's whole
// length is closely sampled.
export const gestureTs = (g: Gesture): Array<number> => {
  const ts: Array<number> = [];
  const run = (a: number, b: number, px: number) => {
    const k = Math.max(1, Math.round(((b - a) * g.len) / px));
    for (let i = 0; i < k; i++) ts.push(a + ((b - a) * i) / k);
  };
  if (g.kind === 'dry') run(0, 1, 1.5);
  else {
    const b = Math.max(g.tR, g.tL - 0.1);
    run(0, g.tR, 1.5);
    if (b > g.tR) run(g.tR, b, 3.2);
    run(b, 1, 1.2);
  }
  ts.push(1);
  return ts;
};

// The gesture's clean outline, which the wet edge and the wash's lift follow.
export const gesturePath = (g: Gesture, map: BrushMap): string => {
  const ts = gestureTs(g);
  const n = ts.length - 1;
  const gr = mulberry32(g.rs ^ 0x6a09e667);
  const grain = () => (gr() - 0.5) * 0.22;
  const left: Array<BrushPoint> = [];
  const right: Array<BrushPoint> = [];
  for (const t of ts) {
    const c = g.centre(t);
    left.push([t * g.len, c - g.half(t, -1) - grain()]);
    right.push([t * g.len, c + g.half(t, 1) + grain()]);
  }
  if (g.endSlant) {
    const edge = g.side < 0 ? left : right;
    edge[n][0] -= g.endSlant;
    edge[n - 1][0] -= g.endSlant * 0.3;
  }
  const tipV =
    g.kind === 'eb'
      ? g.centre(1)
      : (left[n][1] + right[n][1]) / 2 - g.side * g.w * 0.06;
  const tip = map([g.len + (g.kind === 'eb' ? 0.5 : 1), tipV]);
  // The landing presses past u = 0, deepest on the side the brush came from.
  const c0 = g.centre(0);
  const deep = map([-g.press, c0 + g.side * g.w * 0.5]);
  const shallow = map([-g.press * 0.3, c0 - g.side * g.w * 0.1]);
  const [cR, cL] = g.side > 0 ? [deep, shallow] : [shallow, deep];
  const ml = left.map(map);
  const mr = right.reverse().map(map);
  return (
    `M${round1(ml[0][0])} ${round1(ml[0][1])}${curveThrough(ml, round1)}` +
    `Q${round1(tip[0])} ${round1(tip[1])} ${round1(mr[0][0])} ${round1(
      mr[0][1]
    )}${curveThrough(mr, round1)}` +
    `C${round1(cR[0])} ${round1(cR[1])} ${round1(cL[0])} ${round1(
      cL[1]
    )} ${round1(ml[0][0])} ${round1(ml[0][1])}Z`
  );
};

// Bristle: the gesture laid down by the brush's hairs, each a track of its
// own. Loaded tracks overlap, so the ink is densest where they crowd, and the
// hairs on the drying edge run out near the lift. A dry brush's hairs gather
// in three clumps with paper between them. Laid on its side, the hairs part
// as the brush lifts, so a bar ends in dry streaks.
export const bristleMark = (g: Gesture, map: BrushMap): BrushMark => {
  const r = mulberry32(g.rs ^ 0x165667b1);
  const isDry = g.kind === 'dry';
  const isEb = g.kind === 'eb';
  const isBar = g.kind === 'bar';
  const n = Math.max(4, Math.min(10, Math.round(g.w / 1.55)));
  const clumps: Array<number> = [];
  if (isDry)
    for (let c = 0; c < 3; c++)
      clumps.push(-1 + (2 * c + 1) / 3 + (r() - 0.5) * 0.3);
  const hairs: Array<BrushHair> = [];
  for (let j = 0; j < n; j++) {
    let q = -1 + (2 * j + 1) / n + (r() - 0.5) * (0.6 / n);
    if (isDry) {
      const clump = clumps.reduce((a, b) =>
        Math.abs(b - q) < Math.abs(a - q) ? b : a
      );
      q += (clump - q) * 0.3;
    }
    const sd = q < 0 ? -1 : 1;
    const toward = q * g.side;
    // Dry hairs are thin and stand apart; a loaded hair on the drying edge
    // runs out near the lift. Either way the track ends blunt.
    const overlap = isDry ? 0.85 + r() * 0.3 : 1.8 + r() * 0.45;
    let runOut = 2;
    if (!isDry && toward > 0.2)
      runOut = (isBar ? g.tL - 0.1 : g.tL) + r() * (1.08 - g.tL);
    if (isEb && Math.abs(q) > 0.6) runOut = Math.min(runOut, 0.55 + r() * 0.35);
    const fade = 0.05 + r() * 0.1;
    const u0 = -g.press * (0.75 * (1 - q * q) + 0.35 * Math.max(0, toward));
    const uCap =
      g.len -
      g.endSlant * Math.max(0, toward) -
      0.06 * g.w * q * q * (isEb ? 0 : 1) +
      (r() - 0.5) * 1.2;
    const uEnd = Math.min(uCap, (runOut + fade) * g.len);
    // An outer dry hair may run out partway; the inner ones reach the end,
    // so the height holds.
    let ub = uEnd;
    if (isDry && Math.abs(q) > 0.5 && r() < 0.5)
      ub = u0 + (uEnd - u0) * (0.55 + r() * 0.3);
    let opacity: number;
    if (isDry) opacity = 0.56 + r() * 0.18;
    else if (isEb) opacity = 0.78 + r() * 0.16;
    else opacity = 0.6 + r() * 0.3;
    const ua = u0;
    if (ub - ua >= 1.5) {
      const steps = Math.max(4, Math.round((ub - ua) / 3));
      const left: Array<BrushPoint> = [];
      const right: Array<BrushPoint> = [];
      for (let i = 0; i <= steps; i++) {
        const u = ua + (ub - ua) * (i / steps);
        const t = u / g.len;
        const tc = Math.max(0, Math.min(1, t));
        const hAvg = (g.half(tc, -1) + g.half(tc, 1)) / 2;
        const part = isBar ? smooth(g.tL - 0.15, 1, t) : 0;
        const v =
          g.centre(tc) + q * g.half(tc, sd) * (1 - 0.9 / n) * (1 + 0.3 * part);
        const load =
          (1 - 0.6 * smooth(runOut, runOut + fade, t)) * (1 - 0.25 * part);
        const ends = isDry
          ? (0.35 + 0.65 * smooth(ua, ua + 2.5, u)) *
            (0.35 + 0.65 * (1 - smooth(ub - 2.5, ub, u)))
          : 1;
        const bw = Math.max(
          0.15,
          (hAvg / n) *
            overlap *
            load *
            ends *
            (0.55 + 0.45 * smooth(u0, u0 + 2.5, u))
        );
        left.push([u, v - bw]);
        right.push([u, v + bw]);
      }
      const tip = map([ub + 0.35, (left[steps][1] + right[steps][1]) / 2]);
      const foot = map([ua - 0.35, (left[0][1] + right[0][1]) / 2]);
      const ml = left.map(map);
      const mr = right.reverse().map(map);
      hairs.push({
        opacity: Number(round2(opacity)),
        d:
          `M${round1(ml[0][0])} ${round1(ml[0][1])}${curveThrough(
            ml,
            round1
          )}` +
          `Q${round1(tip[0])} ${round1(tip[1])} ${round1(mr[0][0])} ${round1(
            mr[0][1]
          )}${curveThrough(mr, round1)}` +
          `Q${round1(foot[0])} ${round1(foot[1])} ${round1(ml[0][0])} ${round1(
            ml[0][1]
          )}Z`,
      });
    }
  }
  return {
    hairs,
    wet: isDry || isBar ? null : gesturePath(g, map),
  };
};

// A bar: the brush laid on its side, pressed at the left and lifted at the
// right, never shorter than one and a half brush widths.
export const barMark = (
  x0: number,
  middle: number,
  len: number,
  thickness: number,
  seed: number
): BrushMark =>
  bristleMark(
    gesture('bar', Math.max(len, thickness * 1.5), thickness, seed),
    lying(x0, middle)
  );

export const barOutline = (
  x0: number,
  middle: number,
  len: number,
  thickness: number,
  seed: number
): string =>
  gesturePath(
    gesture('bar', Math.max(len, thickness * 1.5), thickness, seed),
    lying(x0, middle)
  );
