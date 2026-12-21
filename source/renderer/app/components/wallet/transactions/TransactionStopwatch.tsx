import React, { useEffect, useState } from 'react';
import { defineMessages, injectIntl } from 'react-intl';
import classNames from 'classnames';
import { TransactionStates } from '../../../domains/WalletTransaction';
import type { TransactionState } from '../../../api/transactions/types';
import type { Intl } from '../../../types/i18nTypes';
import {
  getTransactionStopwatch,
  splitStopwatchSeconds,
} from '../../../utils/transactionStopwatch';
import type { TransactionStopwatch as Stopwatch } from '../../../utils/transactionStopwatch';
import { formattedNumber } from '../../../utils/formatters';
import styles from './TransactionStopwatch.scss';

export const messages = defineMessages({
  heading: {
    id: 'wallet.transaction.stopwatch.heading',
    defaultMessage: '!!!Time to block',
    description:
      'Heading, in the details of a transaction sent in this session of a Dojo build, of the time it took to reach a block.',
  },
  waiting: {
    id: 'wallet.transaction.stopwatch.waiting',
    defaultMessage: '!!!Waiting for a block · {elapsed}',
    description:
      'Running count on a pending transaction sent in this session of a Dojo build. {elapsed} is a duration such as "7 s".',
  },
  landed: {
    id: 'wallet.transaction.stopwatch.landed',
    defaultMessage: '!!!Landed in block {block} after {duration}',
    description:
      'A transaction sent in this session of a Dojo build is in the ledger. {block} is the block height, {duration} a duration such as "8 s".',
  },
  landedUnderOneSlot: {
    id: 'wallet.transaction.stopwatch.landedUnderOneSlot',
    defaultMessage: '!!!Landed in block {block} in under {slot}',
    description:
      'A transaction sent in this session of a Dojo build reached a block whose slot began within half a slot. {slot} is the slot length, such as "1 s".',
  },
  landedNoDuration: {
    id: 'wallet.transaction.stopwatch.landedNoDuration',
    defaultMessage: '!!!Landed in block {block}',
    description:
      'A transaction sent in this session of a Dojo build is in the ledger, and no duration can be given.',
  },
  landedUnknownBlock: {
    id: 'wallet.transaction.stopwatch.landedUnknownBlock',
    defaultMessage: '!!!Landed in a block after {duration}',
    description:
      'A transaction sent in this session of a Dojo build is in the ledger; the wallet gave no block height. {duration} is a duration such as "8 s".',
  },
  landedUnknownBlockUnderOneSlot: {
    id: 'wallet.transaction.stopwatch.landedUnknownBlockUnderOneSlot',
    defaultMessage: '!!!Landed in a block in under {slot}',
    description:
      'A transaction sent in this session of a Dojo build reached a block whose slot began within half a slot; the wallet gave no block height. {slot} is the slot length, such as "1 s".',
  },
  seconds: {
    id: 'wallet.transaction.stopwatch.seconds',
    defaultMessage: '!!!{seconds} s',
    description: 'A duration in seconds, as in "8 s".',
  },
  minutesSeconds: {
    id: 'wallet.transaction.stopwatch.minutesSeconds',
    defaultMessage: '!!!{minutes} min {seconds} s',
    description: 'A duration in minutes and seconds, as in "1 min 5 s".',
  },
  noteWaiting: {
    id: 'wallet.transaction.stopwatch.noteWaiting',
    defaultMessage:
      "!!!Counted by this computer's clock from the moment the wallet accepted the transaction.",
    description:
      'What the running count of a pending transaction in a Dojo build measures.',
  },
  noteLanded: {
    id: 'wallet.transaction.stopwatch.noteLanded',
    defaultMessage:
      "!!!Counted by this computer's clock from the moment the wallet accepted the transaction to the start of the block's slot. The wallet gives block times to the slot, so the time is rounded to one slot ({slot}).",
    description:
      'What the time to block of a transaction in a Dojo build measures, and its precision. {slot} is the slot length, such as "1 s".',
  },
  noteClock: {
    id: 'wallet.transaction.stopwatch.noteClock',
    defaultMessage:
      "!!!No time is shown: this computer's clock puts the start of the block's slot before the moment the wallet accepted the transaction, so the two clocks disagree.",
    description:
      'Why a transaction in a Dojo build shows its block without a time to block.',
  },
  noteUnknown: {
    id: 'wallet.transaction.stopwatch.noteUnknown',
    defaultMessage:
      "!!!No time is shown: the wallet has not given the block's time or the network's slot length.",
    description:
      'Why a transaction in a Dojo build shows its block without a time to block.',
  },
});

type Props = {
  intl: Intl;
  state: TransactionState;
  // When the wallet accepted the transaction, by this computer's clock.
  sentAt: number;
  // The start of the slot of the block that holds it, from the wallet.
  landedAt: Date | null | undefined;
  blockHeight: number | null | undefined;
  // The network's slot length in seconds.
  slotLength: number | null | undefined;
  // `row` is one line for the collapsed transaction; `details` adds a heading
  // and what the time measures.
  variant: 'row' | 'details';
};

const TICK_MS = 1000;

// What the "Time to block" section adds to an expanded transaction at the
// list's usual widths: its heading, the line, a three-line note, and the
// margin it gives the heading after it. The list measures an opened row, so
// this is only its first estimate.
export const STOPWATCH_DETAILS_HEIGHT = 125;

const formatDuration = (intl: Intl, totalSeconds: number): string => {
  const { minutes, seconds } = splitStopwatchSeconds(totalSeconds);
  return minutes > 0
    ? intl.formatMessage(messages.minutesSeconds, {
        minutes: formattedNumber(minutes),
        seconds: formattedNumber(seconds),
      })
    : intl.formatMessage(messages.seconds, {
        seconds: formattedNumber(seconds),
      });
};

const describeStopwatch = (
  intl: Intl,
  stopwatch: Stopwatch,
  slotLength: number | null | undefined
): string | null => {
  if (stopwatch.status === 'waiting') {
    return intl.formatMessage(messages.waiting, {
      elapsed: formatDuration(intl, stopwatch.elapsedSeconds),
    });
  }
  const { blockHeight, seconds, underOneSlot } = stopwatch;
  const block = blockHeight != null ? formattedNumber(blockHeight) : null;
  const slot = slotLength ? formatDuration(intl, slotLength) : null;
  if (seconds == null) {
    return block != null
      ? intl.formatMessage(messages.landedNoDuration, { block })
      : null;
  }
  if (underOneSlot && slot) {
    return block != null
      ? intl.formatMessage(messages.landedUnderOneSlot, { block, slot })
      : intl.formatMessage(messages.landedUnknownBlockUnderOneSlot, { slot });
  }
  const duration = formatDuration(intl, seconds);
  return block != null
    ? intl.formatMessage(messages.landed, { block, duration })
    : intl.formatMessage(messages.landedUnknownBlock, { duration });
};

const noteFor = (
  intl: Intl,
  stopwatch: Stopwatch,
  slotLength: number | null | undefined
): string => {
  if (stopwatch.status === 'waiting')
    return intl.formatMessage(messages.noteWaiting);
  if (stopwatch.noDurationReason === 'clock')
    return intl.formatMessage(messages.noteClock);
  if (stopwatch.noDurationReason === 'unknown' || !slotLength)
    return intl.formatMessage(messages.noteUnknown);
  return intl.formatMessage(messages.noteLanded, {
    slot: formatDuration(intl, slotLength),
  });
};

// A short tapered stroke, drawn with the text's own ink.
function BrushStroke({ className }: { className: string }) {
  return (
    <svg
      className={className}
      viewBox="0 0 24 8"
      aria-hidden="true"
      focusable="false"
    >
      <path d="M1.2 4.6C4.8 2.6 10.4 1.6 15.6 2.1c3 .3 5.6 1.1 7.2 2.1-2.7-.2-5.2 0-8 .5-4.6.8-9 1.6-13.4 1.6-.6 0-.8-1.2-.2-1.7z" />
    </svg>
  );
}

// The stopwatch of a payment this session of a Dojo build sent: a running
// count while it is pending, then the block it landed in and how long that
// took.
function TransactionStopwatch({
  intl,
  state,
  sentAt,
  landedAt,
  blockHeight,
  slotLength,
  variant,
}: Props) {
  const isWaiting = state === TransactionStates.PENDING;
  const [now, setNow] = useState(() => Date.now());
  useEffect(() => {
    if (!isWaiting) return undefined;
    setNow(Date.now());
    const timer = setInterval(() => setNow(Date.now()), TICK_MS);
    return () => clearInterval(timer);
  }, [isWaiting]);

  const stopwatch = getTransactionStopwatch({
    state,
    sentAt,
    landedAt,
    blockHeight,
    slotLength,
    now,
  });
  if (!stopwatch) return null;
  const text = describeStopwatch(intl, stopwatch, slotLength);
  if (!text) return null;

  const line = (
    <span
      className={classNames(
        styles.line,
        stopwatch.status === 'waiting' ? styles.waiting : styles.landed
      )}
      role={stopwatch.status === 'waiting' ? 'timer' : undefined}
    >
      <BrushStroke className={styles.stroke} />
      <span className={styles.text}>{text}</span>
    </span>
  );

  if (variant === 'row') {
    return <div className={styles.row}>{line}</div>;
  }
  return (
    <div className={styles.details}>
      <h2>{intl.formatMessage(messages.heading)}</h2>
      <div>{line}</div>
      <p className={styles.note}>{noteFor(intl, stopwatch, slotLength)}</p>
    </div>
  );
}

export default injectIntl(TransactionStopwatch);
