import React from 'react';
import { IntlProvider } from 'react-intl';
import { cleanup, fireEvent, render, screen } from '@testing-library/react';
import '@testing-library/jest-dom';
import translations from '../../../i18n/locales/en-US.json';
import MithrilDecisionView from './MithrilDecisionView';

const renderView = (offersMithril?: boolean) => {
  const props = { onAccept: jest.fn(), onDecline: jest.fn() };
  render(
    <IntlProvider locale="en-US" messages={translations}>
      <MithrilDecisionView offersMithril={offersMithril} {...props} />
    </IntlProvider>
  );
  return props;
};

describe('MithrilDecisionView', () => {
  afterEach(cleanup);

  it('offers Mithril fast sync and a sync from genesis', () => {
    const { onAccept } = renderView();
    expect(
      screen.getByRole('heading', { name: 'Fast sync with Mithril' })
    ).toBeInTheDocument();
    fireEvent.click(
      screen.getByRole('button', { name: 'Use Mithril fast sync' })
    );
    expect(onAccept).toHaveBeenCalledTimes(1);
    expect(
      screen.getByRole('button', { name: 'Blockchain Sync from Genesis' })
    ).toBeEnabled();
  });

  it('offers only a sync from genesis on a network without Mithril', () => {
    const { onAccept, onDecline } = renderView(false);
    expect(
      screen.getByRole('heading', { name: 'Sync the blockchain' })
    ).toBeInTheDocument();
    expect(
      screen.getByText(/Mithril fast sync is not available on this network/)
    ).toBeVisible();
    expect(
      screen.queryByRole('button', { name: 'Use Mithril fast sync' })
    ).toBeNull();
    fireEvent.click(
      screen.getByRole('button', { name: 'Blockchain Sync from Genesis' })
    );
    expect(onDecline).toHaveBeenCalledTimes(1);
    expect(onAccept).not.toHaveBeenCalled();
  });
});
