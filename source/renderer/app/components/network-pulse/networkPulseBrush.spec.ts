import {
  barMark,
  bristleMark,
  gesture,
  gesturePath,
  lying,
  mulberry32,
  ORIENT,
  standing,
} from './networkPulseBrush';

describe('mulberry32', () => {
  it('gives the same sequence for the same seed, in [0, 1)', () => {
    const a = mulberry32(1);
    const b = mulberry32(1);
    const values = [a(), a(), a()];
    expect([b(), b(), b()]).toEqual(values);
    expect(values[0]).toBeCloseTo(0.627073940588, 10);
    expect(values.every((value) => value >= 0 && value < 1)).toBe(true);
  });
});

describe('gesture', () => {
  it('gives a block the same gesture from its seed every time, keeping nothing between calls', () => {
    const seed = 15705 * 7 + 3;
    const first = gesture('ink', 66, 12.5, seed);
    const again = gesture('ink', 66, 12.5, seed);
    expect(again).not.toBe(first);
    expect(gesturePath(again, ORIENT.up)).toBe(gesturePath(first, ORIENT.up));
    expect(first.lean).toBeCloseTo(2.56016, 4);
    expect(first.side).toBe(-1);
    expect(gesture('ink', 66, 12.5, seed + 7).lean).not.toBeCloseTo(
      first.lean,
      4
    );
  });

  it('keeps a bar level, with no lean', () => {
    expect(gesture('bar', 180, 6.5, 61).lean).toBe(0);
  });

  it("builds a bar's gesture afresh each time, so a bar whose length moves keeps nothing", () => {
    expect(gesture('bar', 180, 6.5, 61)).not.toBe(gesture('bar', 180, 6.5, 61));
  });
});

describe('bristleMark', () => {
  it('draws the same hairs for the same gesture and place', () => {
    const g = gesture('eb', 40, 11, 15705 * 7 + 5);
    const map = standing(100, 121, 1);
    expect(bristleMark(g, map)).toEqual(bristleMark(g, map));
  });

  it("draws a ranking stroke's hairs from its block's seed", () => {
    const mark = bristleMark(
      gesture('ink', 66, 12.5, 15705 * 7 + 3),
      ORIENT.up
    );
    expect(mark.hairs).toHaveLength(8);
    expect(mark.hairs[0].opacity).toBe(0.66);
  });

  it('lays down four to ten hairs by the width of the brush', () => {
    const narrow = bristleMark(gesture('ink', 16, 4, 3), standing(8, 19, -1));
    const wide = bristleMark(gesture('ink', 90, 30, 3), standing(8, 19, -1));
    expect(narrow.hairs.length).toBeGreaterThanOrEqual(4);
    expect(wide.hairs.length).toBeLessThanOrEqual(10);
  });

  it('gives a loaded stroke a wet edge along its outline, and an empty block none', () => {
    const g = gesture('ink', 66, 12.5, 7);
    const map = standing(0, 0, -1);
    expect(bristleMark(g, map).wet).toBe(gesturePath(g, map));
    expect(
      bristleMark(gesture('dry', 40, 10.5, 7), standing(0, 0, -1)).wet
    ).toBeNull();
  });
});

describe('barMark', () => {
  it('lays the brush on its side with no wet edge, never shorter than one and a half widths', () => {
    const bar = barMark(3, 9, 2, 6.5, 61);
    expect(bar.wet).toBeNull();
    expect(bar).toEqual(
      bristleMark(gesture('bar', 9.75, 6.5, 61), lying(3, 9))
    );
  });
});
