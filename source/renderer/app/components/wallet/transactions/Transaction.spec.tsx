import React from 'react';
import {
  render,
  cleanup,
  fireEvent,
  screen,
  waitFor,
} from '@testing-library/react';
import '@testing-library/jest-dom';
import BigNumber from 'bignumber.js';
import { TestDecorator } from '../../../../../../tests/_utils/TestDecorator';
import Transaction from './Transaction';
import {
  DirectDeposit,
  TransactionStates,
  TransactionTypes,
  WalletTransaction,
} from '../../../domains/WalletTransaction';

jest.mock('../../../features/discreet-mode', () => ({
  DiscreetWalletAmount: ({ amount }) => <>{amount.toFormat(6)}</>,
}));

const renderTransaction = (
  directDeposits?: Array<DirectDeposit>,
  overrides: Partial<WalletTransaction> = {}
) => {
  const data = new WalletTransaction({
    id: 'ab'.repeat(32),
    type: TransactionTypes.EXPEND,
    title: '',
    amount: new BigNumber('-25.17'),
    fee: new BigNumber('0.17'),
    deposit: new BigNumber(0),
    date: new Date('2026-12-22T12:00:00.000Z'),
    assets: [],
    description: '',
    addresses: {
      from: ['addr_sender'],
      to: ['addr_receiver'],
      withdrawals: [],
    },
    directDeposits,
    state: TransactionStates.OK,
    confirmations: 3,
    slotNumber: 1,
    epochNumber: 1,
    metadata: null,
  });
  Object.assign(data, overrides);
  return render(
    <TestDecorator>
      <Transaction
        data={data}
        state={TransactionStates.OK}
        isExpanded
        isRestoreActive={false}
        isLastInList={false}
        isShowingMetadata={false}
        isDeletingTransaction={false}
        hasAssetsEnabled
        isLoadingAssets={false}
        currentTimeFormat="hh:mm:ss A"
        walletId="wallet"
        assetTokens={[]}
        onShowMetadata={jest.fn()}
        getUrlByType={jest.fn()}
        deletePendingTransaction={jest.fn()}
        formattedWalletAmount={(amount) => amount.toString()}
        onDetailsToggled={jest.fn()}
        onOpenExternalLink={jest.fn()}
        isInternalAddress={() => false}
        onCopyAssetParam={jest.fn()}
      />
    </TestDecorator>
  ).container;
};

const rowOf = (stakeAddress: string) =>
  screen.getByText(stakeAddress).closest('.addressRow');

describe('Transaction', () => {
  afterEach(cleanup);

  it.each([[undefined], [[]]])(
    'shows no direct deposit section for %p',
    (directDeposits) => {
      renderTransaction(directDeposits);
      expect(screen.queryByText('Direct deposits')).toBeNull();
    }
  );

  it('lists each direct deposit and labels its own address and sub-transaction', () => {
    renderTransaction([
      { stakeAddress: 'stake_own', amount: new BigNumber(10), ours: true },
      {
        stakeAddress: 'stake_other',
        amount: new BigNumber(0),
        ours: false,
        subTransactionId: 'ef'.repeat(32),
      },
    ]);
    expect(screen.getByText('Direct deposits')).toBeInTheDocument();
    expect(rowOf('stake_own')).toHaveTextContent('10.000000 ADA · This wallet');
    expect(rowOf('stake_own')).not.toHaveTextContent('Sub-transaction');
    expect(rowOf('stake_other')).toHaveTextContent(
      '0.000000 ADA · Sub-transaction'
    );
    expect(rowOf('stake_other')).not.toHaveTextContent('This wallet');
  });

  it('explains direct deposits behind an info button', async () => {
    renderTransaction([
      { stakeAddress: 'stake_own', amount: new BigNumber(10), ours: true },
    ]);
    const explanation =
      'A direct deposit adds ada to the reward account of a stake address.';
    expect(screen.queryByText(explanation)).toBeNull();
    fireEvent.click(screen.getByRole('button', { name: 'Direct deposits' }));
    await waitFor(() =>
      expect(screen.getByText(explanation)).toBeInTheDocument()
    );
  });

  describe('a deposit that arrives', () => {
    const id = 'ab'.repeat(32);
    const incoming = {
      type: TransactionTypes.INCOME,
      amount: new BigNumber(0),
      fee: new BigNumber(0),
    };
    const own = (amount: number, subTransactionId?: string) => ({
      stakeAddress: 'stake_own',
      amount: new BigNumber(amount),
      ours: true,
      ...(subTransactionId ? { subTransactionId } : {}),
    });
    const titleAndAmount = (container: HTMLElement) =>
      container.querySelector('.header');

    it('titles the row and shows the sum of the wallet’s deposits', () => {
      const container = renderTransaction(
        [
          own(10),
          { ...own(5), stakeAddress: 'stake_own_two' },
          {
            stakeAddress: 'stake_other',
            amount: new BigNumber(7),
            ours: false,
          },
        ],
        incoming
      );
      expect(titleAndAmount(container)).toHaveTextContent(
        'Direct deposit received15.000000ADA'
      );
    });

    it('keeps the usual row when ada also reaches an address', () => {
      const container = renderTransaction([own(10)], {
        ...incoming,
        amount: new BigNumber(3),
      });
      expect(titleAndAmount(container)).toHaveTextContent(
        'ADA received3.000000ADA'
      );
    });

    it('keeps the usual row for a payment into another address', () => {
      const container = renderTransaction([
        { stakeAddress: 'stake_other', amount: new BigNumber(25), ours: false },
      ]);
      expect(titleAndAmount(container)).toHaveTextContent(
        'ADA sent-25.170000ADA'
      );
    });

    it('headlines a sub-transaction’s deposit in its own entry only', () => {
      const entry = renderTransaction([own(9, id)], incoming);
      expect(titleAndAmount(entry)).toHaveTextContent(
        'Direct deposit received9.000000ADA'
      );
      cleanup();
      const carrier = renderTransaction([own(9, 'ef'.repeat(32))], incoming);
      expect(titleAndAmount(carrier)).toHaveTextContent(
        'ADA received0.000000ADA'
      );
      expect(rowOf('stake_own')).toHaveTextContent('9.000000 ADA');
    });

    it('keeps the usual row without the field', () => {
      const container = renderTransaction(undefined, incoming);
      expect(titleAndAmount(container)).toHaveTextContent(
        'ADA received0.000000ADA'
      );
    });
  });

  it('adds no deposit into the transaction’s amount or a total', () => {
    const container = renderTransaction([
      { stakeAddress: 'stake_own', amount: new BigNumber(10), ours: true },
      { stakeAddress: 'stake_other', amount: new BigNumber(25), ours: false },
    ]);
    expect(container).toHaveTextContent('25.17');
    ['35.0', '15.17', '50.17', '60.17'].forEach((total) =>
      expect(container).not.toHaveTextContent(total)
    );
  });
});
