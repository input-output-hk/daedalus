import {
  WASH,
  WASH_TILE_SIZE,
  moundPath,
  washShape,
  washSkew,
  washTilePhase,
} from './networkPulseWash';

const numbers = (d: string) => (d.match(/-?\d+(\.\d+)?/g) || []).map(Number);

describe('washShape', () => {
  it('gives a mark the same wash from its seed every time', () => {
    const seed = 15705 * 7 + 3;
    const wash = washShape('ink', 66, seed, 98);
    expect(washShape('ink', 66, seed, 98)).toEqual(wash);
    expect(wash.opacity).toBe(0.86);
    expect(washShape('ink', 66, seed + 7, 98).pool).not.toBe(wash.pool);
  });

  it("keeps each mark's strength within its kind's range", () => {
    for (let seed = 1; seed < 200; seed++) {
      const empty = washShape('dry', 40, seed, 98).opacity;
      const loaded = washShape('eb', 40, seed, 68).opacity;
      const { emptyStrength, loadedStrength } = WASH;
      expect(empty).toBeGreaterThanOrEqual(emptyStrength.from);
      expect(empty).toBeLessThanOrEqual(
        emptyStrength.from + emptyStrength.range
      );
      expect(loaded).toBeGreaterThanOrEqual(loadedStrength.from);
      expect(loaded).toBeLessThanOrEqual(
        loadedStrength.from + loadedStrength.range
      );
    }
  });

  it("stops a ranking block's bloom short of the limit line", () => {
    const top = (d: string) =>
      Math.min(...numbers(d).filter((_, index) => index % 2 === 1));
    for (let seed = 1; seed < 50; seed++) {
      const { bloom } = washShape('ink', 100, seed, 98);
      expect(top(bloom)).toBeGreaterThan(-(98 - WASH.bloomHeadroom) * 1.3);
    }
  });
});

describe('moundPath', () => {
  it('stands on the line and reaches the sink below it', () => {
    const d = moundPath(40, 30, 5, 0, 2, 7);
    const [x0, y0] = numbers(d);
    expect(y0).toBe(7);
    expect(x0).toBeLessThan(0);
    expect(d.endsWith('Z')).toBe(true);
  });
});

describe('washSkew', () => {
  it('leans a wash against its stroke by the stroke lean over its length', () => {
    expect(washSkew(0, 50)).toBeCloseTo(0);
    expect(washSkew(5, 50)).toBeCloseTo((Math.atan(-0.1) * 180) / Math.PI);
    expect(washSkew(5, 0)).toBe(0);
  });
});

describe('washTilePhase', () => {
  it('offsets the tiles by the position of a fixed moment, within one tile', () => {
    expect(washTilePhase(300)).toBe(300 - WASH_TILE_SIZE);
    expect(washTilePhase(-10)).toBe(WASH_TILE_SIZE - 10);
    expect(washTilePhase(-6.6e9)).toBeGreaterThanOrEqual(0);
    expect(washTilePhase(-6.6e9)).toBeLessThan(WASH_TILE_SIZE);
  });
});
