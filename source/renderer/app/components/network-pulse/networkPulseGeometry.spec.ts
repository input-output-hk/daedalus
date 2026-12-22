import { ORIENT, bristleMark, gesture, gesturePath } from './networkPulseBrush';
import { markGeometry } from './networkPulseGeometry';
import type { MarkGeometry, MarkSpec } from './networkPulseGeometry';
import { washShape } from './networkPulseWash';

const ROOM = { ranking: 98, endorser: 68 };

// The marks of a window of `size` blocks ending at block `last`: a ranking
// stroke for each block and an endorser stroke for every other one, whose
// length follows the largest endorser block in view, as on the timeline.
const windowMarks = (last: number, size: number): Array<MarkSpec> => {
  const blockNums = Array.from(
    { length: size },
    (_, index) => last - size + 1 + index
  );
  const certified = blockNums.filter((blockNum) => blockNum % 2 === 0);
  const bytes = certified.map((blockNum) => 1000 + ((blockNum * 7919) % 50000));
  const largest = Math.max(...bytes);
  return [
    ...blockNums.map((blockNum) => ({
      key: `b${blockNum}`,
      kind: 'ink' as const,
      len: 33 + (blockNum % 60),
      width: 12.5,
      seed: blockNum * 7 + 3,
    })),
    ...certified.map((blockNum, index) => ({
      key: `e${blockNum}`,
      kind: 'eb' as const,
      len: 66 * (1 / 3 + (2 / 3) * Math.sqrt(bytes[index] / largest)) - 4,
      width: 11,
      seed: blockNum * 7 + 5,
    })),
  ];
};

describe('markGeometry', () => {
  it("builds a ranking stroke's brush, outline, lean and wash from one gesture", () => {
    const seed = 15705 * 7 + 3;
    const geometry = markGeometry(
      new Map(),
      [{ key: 'b15705', kind: 'ink', len: 66, width: 12.5, seed }],
      ROOM
    ).get('b15705');
    const g = gesture('ink', 66, 12.5, seed);
    expect(geometry.brush).toEqual(bristleMark(g, ORIENT.up));
    expect(geometry.outline).toBe(gesturePath(g, ORIENT.up));
    expect(geometry.lean).toBe(g.lean);
    expect(geometry.wash).toEqual(washShape('ink', 66, seed, ROOM.ranking));
  });

  it("hangs an endorser stroke and gives its wash the endorser register's room", () => {
    const seed = 15705 * 7 + 5;
    const geometry = markGeometry(
      new Map(),
      [{ key: 'e15705', kind: 'eb', len: 40, width: 11, seed }],
      ROOM
    ).get('e15705');
    const g = gesture('eb', 40, 11, seed);
    expect(geometry.outline).toBe(gesturePath(g, ORIENT.down));
    expect(geometry.wash).toEqual(washShape('eb', 40, seed, ROOM.endorser));
  });

  it('keeps what it built for a mark whose inputs are unchanged and rebuilds one whose length changed', () => {
    const marks = windowMarks(200, 30);
    const first = markGeometry(new Map(), marks, ROOM);
    const again = markGeometry(first, marks, ROOM);
    marks.forEach(({ key }) => expect(again.get(key)).toBe(first.get(key)));
    const longer = marks.map((mark) =>
      mark.key === 'b200' ? { ...mark, len: mark.len + 5 } : mark
    );
    const rebuilt = markGeometry(again, longer, ROOM);
    expect(rebuilt.get('b200')).not.toBe(again.get('b200'));
    expect(rebuilt.get('b199')).toBe(again.get('b199'));
    expect(rebuilt.size).toBe(again.size);
  });

  it('holds only the marks in view while many more blocks than a window holds pass through it', () => {
    const size = 30;
    let kept = new Map<string, MarkGeometry>();
    for (let last = size; last < size + 600; last += 1) {
      const marks = windowMarks(last, size);
      kept = markGeometry(kept, marks, ROOM);
      expect(kept.size).toBe(marks.length);
      expect(kept.size).toBeLessThanOrEqual(size + size / 2);
      expect(kept.has(`b${last - size}`)).toBe(false);
      expect(kept.has(`e${last - size}`)).toBe(false);
    }
  });
});
