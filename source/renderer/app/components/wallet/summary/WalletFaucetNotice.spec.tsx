import React from 'react';
import BigNumber from 'bignumber.js';
import { IntlProvider } from 'react-intl';
import { ThemeProvider } from 'react-polymorph/lib/components/ThemeProvider';
import { SimpleSkins } from 'react-polymorph/lib/skins/simple';
import { SimpleDefaults } from 'react-polymorph/lib/themes/simple';
import { cleanup, fireEvent, render, screen } from '@testing-library/react';
import '@testing-library/jest-dom';
import translations from '../../../i18n/locales/en-US.json';
import { daedalusTheme } from '../../../themes/daedalus';
import { themeOverrides } from '../../../themes/overrides';

import WalletFaucetNotice from './WalletFaucetNotice';

const faucetUrl = 'https://faucet.leios.play.dev.cardano.org/basic-faucet';

const renderNotice = (overrides = {}) => {
  const props = {
    faucetUrl,
    isSynced: true,
    amount: new BigNumber(0),
    onOpenExternalLink: jest.fn(),
    ...overrides,
  };
  render(
    <ThemeProvider
      theme={daedalusTheme}
      skins={SimpleSkins}
      variables={SimpleDefaults}
      themeOverrides={themeOverrides}
    >
      <IntlProvider locale="en-US" messages={translations}>
        <WalletFaucetNotice {...props} />
      </IntlProvider>
    </ThemeProvider>
  );
  return props;
};

const faucetButton = () => screen.queryByRole('button', { name: /faucet/i });

describe('WalletFaucetNotice', () => {
  afterEach(cleanup);

  it('is hidden while the wallet syncs', () => {
    renderNotice({ isSynced: false });
    expect(faucetButton()).not.toBeInTheDocument();
  });

  it('offers the faucet for a synced wallet with a zero balance', () => {
    const { onOpenExternalLink } = renderNotice();
    expect(
      screen.getByText(/Request test ada for it from the network faucet/)
    ).toBeInTheDocument();
    fireEvent.click(faucetButton());
    expect(onOpenExternalLink).toHaveBeenCalledWith(faucetUrl);
  });

  it('is hidden for a synced wallet with funds', () => {
    renderNotice({ amount: new BigNumber(1.5) });
    expect(faucetButton()).not.toBeInTheDocument();
  });

  it('is hidden in a build whose network has no faucet', () => {
    renderNotice({ faucetUrl: undefined });
    expect(faucetButton()).not.toBeInTheDocument();
  });
});
