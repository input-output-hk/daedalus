import {
  getTransactionStopwatch,
  splitStopwatchSeconds,
} from './transactionStopwatch';
import { TransactionStates } from '../domains/WalletTransaction';

const sentAt = Date.parse('2026-12-20T13:20:34.200Z');
const input = {
  state: TransactionStates.OK,
  sentAt,
  landedAt: new Date('2026-12-20T13:20:42Z'),
  blockHeight: 10296,
  slotLength: 1,
  now: sentAt + 60000,
};

describe('getTransactionStopwatch', () => {
  it('counts whole seconds since the wallet accepted a pending transaction', () => {
    expect(
      getTransactionStopwatch({
        ...input,
        state: TransactionStates.PENDING,
        landedAt: undefined,
        blockHeight: undefined,
        now: sentAt + 7900,
      })
    ).toEqual({ status: 'waiting', elapsedSeconds: 7 });
  });

  it('never counts below zero when the clock steps back', () => {
    expect(
      getTransactionStopwatch({
        ...input,
        state: TransactionStates.PENDING,
        now: sentAt - 5000,
      })
    ).toEqual({ status: 'waiting', elapsedSeconds: 0 });
  });

  it('gives the block and the time to its slot, rounded to the slot', () => {
    expect(getTransactionStopwatch(input)).toEqual({
      status: 'landed',
      blockHeight: 10296,
      seconds: 8,
      underOneSlot: false,
      noDurationReason: null,
    });
  });

  it('rounds to the slot length when slots are longer than a second', () => {
    expect(
      getTransactionStopwatch({
        ...input,
        landedAt: new Date(sentAt + 8700),
        slotLength: 2,
      })
    ).toMatchObject({ seconds: 8, underOneSlot: false });
    expect(
      getTransactionStopwatch({
        ...input,
        landedAt: new Date(sentAt + 9100),
        slotLength: 2,
      })
    ).toMatchObject({ seconds: 10 });
  });

  it('keeps a fraction only when the slot is shorter than a second', () => {
    expect(
      getTransactionStopwatch({
        ...input,
        landedAt: new Date(sentAt + 7790),
        slotLength: 0.2,
      })
    ).toMatchObject({ seconds: 7.8 });
  });

  it('reports a block whose slot began within half a slot as under one slot', () => {
    expect(
      getTransactionStopwatch({
        ...input,
        landedAt: new Date(sentAt + 400),
      })
    ).toEqual({
      status: 'landed',
      blockHeight: 10296,
      seconds: 0,
      underOneSlot: true,
      noDurationReason: null,
    });
  });

  it('treats a block up to a slot early as clock jitter', () => {
    expect(
      getTransactionStopwatch({
        ...input,
        landedAt: new Date(sentAt - 900),
      })
    ).toMatchObject({ seconds: 0, underOneSlot: true });
  });

  it('gives no duration when the clocks disagree by a slot or more', () => {
    expect(
      getTransactionStopwatch({
        ...input,
        landedAt: new Date(sentAt - 1000),
      })
    ).toEqual({
      status: 'landed',
      blockHeight: 10296,
      seconds: null,
      underOneSlot: false,
      noDurationReason: 'clock',
    });
  });

  it('gives no duration without a slot length or a block time', () => {
    expect(
      getTransactionStopwatch({ ...input, slotLength: null })
    ).toMatchObject({
      seconds: null,
      blockHeight: 10296,
      noDurationReason: 'unknown',
    });
    expect(getTransactionStopwatch({ ...input, slotLength: 0 })).toMatchObject({
      seconds: null,
    });
    expect(getTransactionStopwatch({ ...input, landedAt: null })).toMatchObject(
      { seconds: null }
    );
    expect(
      getTransactionStopwatch({ ...input, landedAt: new Date('not a date') })
    ).toMatchObject({ seconds: null });
  });

  it('leaves out a block height the wallet did not give', () => {
    expect(
      getTransactionStopwatch({ ...input, blockHeight: undefined })
    ).toMatchObject({ blockHeight: null, seconds: 8 });
    expect(
      getTransactionStopwatch({ ...input, blockHeight: Number.NaN })
    ).toMatchObject({ blockHeight: null });
  });

  it('has nothing to show for a transaction this session did not send', () => {
    expect(getTransactionStopwatch({ ...input, sentAt: null })).toBeNull();
    expect(getTransactionStopwatch({ ...input, sentAt: undefined })).toBeNull();
  });

  it('has nothing to show for an expired or failed transaction', () => {
    expect(
      getTransactionStopwatch({ ...input, state: TransactionStates.EXPIRED })
    ).toBeNull();
    expect(
      getTransactionStopwatch({ ...input, state: TransactionStates.FAILED })
    ).toBeNull();
  });
});

describe('splitStopwatchSeconds', () => {
  it('splits a count of seconds into minutes and seconds', () => {
    expect(splitStopwatchSeconds(8)).toEqual({ minutes: 0, seconds: 8 });
    expect(splitStopwatchSeconds(65)).toEqual({ minutes: 1, seconds: 5 });
    expect(splitStopwatchSeconds(600)).toEqual({ minutes: 10, seconds: 0 });
  });

  it('keeps a tenth of a second', () => {
    expect(splitStopwatchSeconds(67.8)).toEqual({ minutes: 1, seconds: 7.8 });
  });
});
