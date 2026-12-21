import React from 'react';
import { render, cleanup, act, screen } from '@testing-library/react';
import '@testing-library/jest-dom';
import { TestDecorator } from '../../../../../../tests/_utils/TestDecorator';
import TransactionStopwatch from './TransactionStopwatch';
import { TransactionStates } from '../../../domains/WalletTransaction';
import type { TransactionState } from '../../../api/transactions/types';

const sentAt = Date.parse('2026-12-20T13:20:34.200Z');

const renderStopwatch = (
  props: Partial<{
    state: TransactionState;
    landedAt: Date | null;
    blockHeight: number | null;
    slotLength: number | null;
    variant: 'row' | 'details';
  }> = {}
) =>
  render(
    <TestDecorator>
      <TransactionStopwatch
        state={TransactionStates.OK}
        sentAt={sentAt}
        landedAt={new Date('2026-12-20T13:20:42Z')}
        blockHeight={10296}
        slotLength={1}
        variant="row"
        {...props}
      />
    </TestDecorator>
  ).container;

describe('TransactionStopwatch', () => {
  afterEach(() => {
    cleanup();
    jest.useRealTimers();
  });

  it('counts up each second while the transaction is pending', () => {
    jest.useFakeTimers();
    jest.setSystemTime(sentAt + 2000);
    renderStopwatch({ state: TransactionStates.PENDING });
    expect(screen.getByRole('timer')).toHaveTextContent(
      'Waiting for a block · 2 s'
    );
    act(() => {
      // Advancing the timers moves the fake clock by the same second.
      jest.setSystemTime(sentAt + 64000);
      jest.advanceTimersByTime(1000);
    });
    expect(screen.getByRole('timer')).toHaveTextContent(
      'Waiting for a block · 1 min 5 s'
    );
  });

  it('names the block and the time to it once the transaction is in the ledger', () => {
    const container = renderStopwatch();
    expect(container).toHaveTextContent('Landed in block 10,296 after 8 s');
    expect(screen.queryByRole('timer')).toBeNull();
  });

  it('says under one slot when the block began within half a slot', () => {
    expect(
      renderStopwatch({ landedAt: new Date(sentAt + 300) })
    ).toHaveTextContent('Landed in block 10,296 in under 1 s');
  });

  it('names the block alone when no time can be given', () => {
    const container = renderStopwatch({ slotLength: null });
    expect(container).toHaveTextContent('Landed in block 10,296');
    expect(container).not.toHaveTextContent('after');
  });

  it('explains in the details what the time measures and its precision', () => {
    const container = renderStopwatch({ variant: 'details' });
    expect(container).toHaveTextContent('Time to block');
    expect(container).toHaveTextContent(
      "Counted by this computer's clock from the moment the wallet accepted the transaction to the start of the block's slot. The wallet gives block times to the slot, so the time is rounded to one slot (1 s)."
    );
  });

  it('explains in the details why a time is missing when the clocks disagree', () => {
    expect(
      renderStopwatch({
        variant: 'details',
        landedAt: new Date(sentAt - 5000),
      })
    ).toHaveTextContent(
      "No time is shown: this computer's clock puts the start of the block's slot before the moment the wallet accepted the transaction, so the two clocks disagree."
    );
  });

  it('renders nothing for an expired transaction', () => {
    expect(
      renderStopwatch({ state: TransactionStates.EXPIRED })
    ).toBeEmptyDOMElement();
  });
});
