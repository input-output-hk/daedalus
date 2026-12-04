import {
  MAINNET,
  MAINNET_FLIGHT,
  PREPROD,
} from '../../../common/types/environment.types';

// An immutable chunk file covers 10 * k slots, which is one Byron epoch
// (21,600 slots on mainnet and preprod). A Shelley-era epoch is 10 * k / f
// slots with f = 0.05: 432,000 on mainnet and preprod (k = 2160) and 86,400 on
// preview (k = 432). Either way that is 20 chunks per Shelley-era epoch.
// Not to be confused with k = 2160 itself.
const CHUNKS_PER_EPOCH = 20;

// Byron epochs before the Shelley hard fork. Each holds a single chunk, so
// chunks below this number map one-to-one onto epochs. Preview, and networks
// not listed, start in a Shelley-based era.
const BYRON_EPOCHS: Record<string, number> = {
  [MAINNET]: 208,
  [MAINNET_FLIGHT]: 208,
  [PREPROD]: 4,
};

const chunkToEpoch = (chunk: number, byronEpochs: number): number =>
  chunk < byronEpochs
    ? chunk
    : byronEpochs + Math.floor((chunk - byronEpochs) / CHUNKS_PER_EPOCH);

// Chunk form: immutable chunk numbers from watchdog probe events
export function computeBehindByEpochs(
  localImmutableCount: number,
  latestCertifiedImmutable: number,
  network?: string
): number;
// Tip form: tip objects + snapshot epoch (storybook usage / legacy)
export function computeBehindByEpochs(
  localTip: { epoch: number } | null,
  networkTip: { epoch: number } | null,
  snapshotEpoch: number
): number;
export function computeBehindByEpochs(
  a: number | { epoch: number } | null,
  b: number | { epoch: number } | null,
  c?: number | string
): number {
  if (typeof c === 'number') {
    const localEpoch = a != null && typeof a === 'object' ? a.epoch : 0;
    return Math.max(0, c - localEpoch);
  }
  const byronEpochs = (c && BYRON_EPOCHS[c]) || 0;
  const local = typeof a === 'number' ? a : 0;
  const latest = typeof b === 'number' ? b : 0;
  return Math.max(
    0,
    chunkToEpoch(latest, byronEpochs) - chunkToEpoch(local, byronEpochs)
  );
}
