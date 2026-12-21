import { TransactionStates } from '../domains/WalletTransaction';
import type { TransactionState } from '../api/transactions/types';

// What the stopwatch of a transaction this session sent shows: a running
// count while the wallet holds it as pending, and the block it landed in once
// it is in the ledger.
export type TransactionStopwatch =
  | {
      status: 'waiting';
      elapsedSeconds: number;
    }
  | {
      status: 'landed';
      blockHeight: number | null;
      // Rounded to the slot, the precision of the wallet's block times. Null
      // when no duration can be given, for the reason in `noDurationReason`.
      seconds: number | null;
      // The rounded time is zero: the block's slot began less than half a
      // slot after the wallet accepted the transaction.
      underOneSlot: boolean;
      // `unknown`: the wallet gave no block time, or the slot length is not
      // known. `clock`: this computer's clock puts the block's slot a slot or
      // more before the moment the wallet accepted the transaction.
      noDurationReason: 'unknown' | 'clock' | null;
    };

export type TransactionStopwatchInput = {
  state: TransactionState;
  // When the wallet accepted the transaction, by this computer's clock, in
  // milliseconds since the epoch.
  sentAt: number | null | undefined;
  // The start of the slot of the block that holds the transaction, from the
  // wallet's `inserted_at.time`.
  landedAt: Date | null | undefined;
  blockHeight: number | null | undefined;
  // The network's slot length in seconds, from the wallet's network
  // parameters.
  slotLength: number | null | undefined;
  now: number;
};

const isFiniteNumber = (value: unknown): value is number =>
  typeof value === 'number' && Number.isFinite(value);

// The stopwatch of a transaction, or null when it has none: one this session
// did not send, or one that expired or failed.
export const getTransactionStopwatch = ({
  state,
  sentAt,
  landedAt,
  blockHeight,
  slotLength,
  now,
}: TransactionStopwatchInput): TransactionStopwatch | null => {
  if (!isFiniteNumber(sentAt)) return null;
  if (state === TransactionStates.PENDING) {
    return {
      status: 'waiting',
      elapsedSeconds: Math.max(0, Math.floor((now - sentAt) / 1000)),
    };
  }
  if (state !== TransactionStates.OK) return null;
  const height =
    isFiniteNumber(blockHeight) && blockHeight >= 0 ? blockHeight : null;
  const landedMs =
    landedAt instanceof Date && isFiniteNumber(landedAt.getTime())
      ? landedAt.getTime()
      : null;
  if (landedMs == null || !isFiniteNumber(slotLength) || slotLength <= 0) {
    return {
      status: 'landed',
      blockHeight: height,
      seconds: null,
      underOneSlot: false,
      noDurationReason: 'unknown',
    };
  }
  const slotMs = slotLength * 1000;
  const durationMs = landedMs - sentAt;
  if (durationMs <= -slotMs) {
    return {
      status: 'landed',
      blockHeight: height,
      seconds: null,
      underOneSlot: false,
      noDurationReason: 'clock',
    };
  }
  const slots = Math.max(0, Math.round(durationMs / slotMs));
  return {
    status: 'landed',
    blockHeight: height,
    // Whole milliseconds, so that a slot of 0.2 s gives 7.8 and not 7.800…01.
    seconds: Math.round(slots * slotMs) / 1000,
    underOneSlot: slots === 0,
    noDurationReason: null,
  };
};

// A count of seconds as minutes and seconds, for "1 min 5 s". Fractions of a
// second, which only a slot shorter than a second gives, stay on the seconds.
export const splitStopwatchSeconds = (
  totalSeconds: number
): {
  minutes: number;
  seconds: number;
} => {
  const minutes = Math.floor(totalSeconds / 60);
  const seconds = Math.round((totalSeconds - minutes * 60) * 10) / 10;
  return { minutes, seconds };
};
