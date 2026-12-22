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

  describe('utxo_too_small', () => {
    const UTXO_TOO_SMALL_ID = 'api.errors.utxoTooSmall';

    it('reads the minimum from the structured info', () => {
      const error = thrownBy({
        code: 'utxo_too_small',
        message: 'One of the outputs has too little ada.',
        info: {
          tx_output_index: 0,
          tx_output_lovelace_specified: { quantity: 1000, unit: 'lovelace' },
          tx_output_lovelace_required_minimum: {
            quantity: 1155080,
            unit: 'lovelace',
          },
        },
      });
      expect(error.id).toBe(UTXO_TOO_SMALL_ID);
      expect(error.values.minimumAda).toBe('1.155080');
    });

    it('reads the minimum from the old message text', () => {
      const error = thrownBy({
        code: 'utxo_too_small',
        message: 'Expected min coin value: 1.170000 ada',
      });
      expect(error.id).toBe(UTXO_TOO_SMALL_ID);
      expect(error.values.minimumAda).toBe('1.170000');
    });

    it('prefers the old message text when both are present', () => {
      const error = thrownBy({
        code: 'utxo_too_small',
        message: 'Expected min coin value: 1.170000 ada',
        info: {
          tx_output_lovelace_required_minimum: {
            quantity: 2000000,
            unit: 'lovelace',
          },
        },
      });
      expect(error.values.minimumAda).toBe('1.170000');
    });

    it('gives a minimum of zero when neither is present', () => {
      const error = thrownBy({ code: 'utxo_too_small', message: 'Too small.' });
      expect(error.id).toBe(UTXO_TOO_SMALL_ID);
      expect(error.values.minimumAda).toBe(0);
    });

    it('gives a minimum of zero when the structured quantity is zero', () => {
      const error = thrownBy({
        code: 'utxo_too_small',
        message: 'Too small.',
        info: { tx_output_lovelace_required_minimum: { quantity: 0 } },
      });
      expect(error.values.minimumAda).toBe(0);
    });

    it('gives a minimum of zero when the structured quantity is negative', () => {
      const error = thrownBy({
        code: 'utxo_too_small',
        message: 'Too small.',
        info: { tx_output_lovelace_required_minimum: { quantity: -5 } },
      });
      expect(error.values.minimumAda).toBe(0);
    });

    it('leaves other error codes without a minimum', () => {
      const error = thrownBy({
        code: 'bad_request',
        message: 'Bad request.',
        info: {
          tx_output_lovelace_required_minimum: { quantity: 1155080 },
        },
      });
      expect(error.id).not.toBe(UTXO_TOO_SMALL_ID);
      expect(error.values.minimumAda).toBeUndefined();
    });

    it('gives a minimum of zero when the structured quantity is not valid', () => {
      const error = thrownBy({
        code: 'utxo_too_small',
        message: 'Too small.',
        info: {
          tx_output_lovelace_required_minimum: { quantity: 'abc' },
        },
      });
      expect(error.values.minimumAda).toBe(0);
    });
  });
});
