// How far back the pulse looks, and how often it reads.
export const PULSE_WINDOW_MS = 5 * 60 * 1000;
export const PULSE_POLL_MS = 2000;

// Keeps the readings within the window of the newest one, oldest first. A
// reading taken at the same time as the last one is dropped. One taken
// earlier means the clock stepped back, so the window starts again from it.
export const addPulseSample = <Sample extends { takenAt: number }>(
  samples: Array<Sample>,
  sample: Sample,
  windowMs: number = PULSE_WINDOW_MS
): Array<Sample> => {
  const last = samples[samples.length - 1];
  if (last && sample.takenAt === last.takenAt) return samples;
  if (last && sample.takenAt < last.takenAt) return [sample];
  const since = sample.takenAt - windowMs;
  return [...samples.filter(({ takenAt }) => takenAt >= since), sample];
};
