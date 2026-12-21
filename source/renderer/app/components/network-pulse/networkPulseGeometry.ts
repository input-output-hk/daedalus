import {
  ORIENT,
  bristleMark,
  gesture,
  gesturePath,
  round2,
} from './networkPulseBrush';
import type { BrushKind, BrushMark } from './networkPulseBrush';
import { washShape } from './networkPulseWash';
import type { WashShape } from './networkPulseWash';

// What a timeline mark is built from. `key` names the mark across readings.
export type MarkSpec = {
  key: string;
  kind: BrushKind;
  len: number;
  width: number;
  seed: number;
};

export type MarkGeometry = {
  // The inputs this geometry was built from.
  inputs: string;
  brush: BrushMark;
  // The stroke's clean outline, for the wash's lift.
  outline: string;
  lean: number;
  wash: WashShape;
};

// The height a wash may reach from the line in each register.
export type WashRoom = { ranking: number; endorser: number };

// Each timeline mark's brush, outline and wash, in the mark's own
// coordinates, so a reading only moves it. A mark whose inputs match its
// entry in `previous` keeps that entry; any other mark is built afresh from
// one gesture. The result holds only the marks passed in, so a block that
// leaves the window takes its geometry with it, and a stroke whose length
// follows the largest block in view replaces its own entry when that changes.
export const markGeometry = (
  previous: Map<string, MarkGeometry>,
  marks: Array<MarkSpec>,
  room: WashRoom
): Map<string, MarkGeometry> => {
  const next = new Map<string, MarkGeometry>();
  marks.forEach(({ key, kind, len, width, seed }) => {
    const isEndorser = kind === 'eb';
    const washRoom = isEndorser ? room.endorser : room.ranking;
    const inputs = `${kind}|${round2(len)}|${width}|${seed}|${washRoom}`;
    const known = previous.get(key);
    if (known && known.inputs === inputs) {
      next.set(key, known);
      return;
    }
    const g = gesture(kind, len, width, seed);
    const map = ORIENT[isEndorser ? 'down' : 'up'];
    next.set(key, {
      inputs,
      brush: bristleMark(g, map),
      outline: gesturePath(g, map),
      lean: g.lean,
      wash: washShape(kind === 'bar' ? 'ink' : kind, len, seed, washRoom),
    });
  });
  return next;
};
