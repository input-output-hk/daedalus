import BigNumber from 'bignumber.js';
import { handleNotEnoughMoneyError } from './errors';
import ApiError from '../domains/ApiError';

jest.mock('../utils/logging', () => ({
  logger: {
    debug: jest.fn(),
    info: jest.fn(),
    warn: jest.fn(),
    error: jest.fn(),
  },
}));

const DREP_MESSAGE_ID = 'api.errors.conwayWalletNotDelegatedToDRep';

const balance = (wallet: number, available: number, rewards: number) => ({
  walletBalance: new BigNumber(wallet),
  availableBalance: new BigNumber(available),
  rewardsBalance: new BigNumber(rewards),
});

const thrownBy = (
  error: Record<string, unknown>,
  balances = balance(10, 10, 4)
): ApiError => {
  try {
    handleNotEnoughMoneyError(error as any, balances);
  } catch (thrown) {
    return thrown as ApiError;
  }
  throw new Error('handleNotEnoughMoneyError did not throw');
};

describe('handleNotEnoughMoneyError', () => {
  it('maps a refused fee estimate to the DRep message', () => {
    const error = thrownBy({
      code: 'withdrawal_not_possible_without_vote',
      message: 'Withdrawal not possible without delegating to a DRep.',
    });
    expect(error.id).toBe(DREP_MESSAGE_ID);
  });

  it('maps a refused coin selection to the DRep message', () => {
    const error = thrownBy(
      { code: 'withdrawal_not_possible_without_vote', message: '' },
      balance(10, 10, 10)
    );
    expect(error.id).toBe(DREP_MESSAGE_ID);
  });

  it('keeps the pending transactions message for a not enough money error', () => {
    const error = thrownBy({ code: 'not_enough_money' }, balance(10, 5, 0));
    expect(error.id).toBe('api.errors.CanNotCalculateTransactionFeesError');
  });

  it('keeps the not enough funds message for a not enough money error', () => {
    const error = thrownBy({ code: 'not_enough_money' }, balance(10, 10, 0));
    expect(error.id).toBe('api.errors.NotEnoughFundsForTransactionError');
  });
});
