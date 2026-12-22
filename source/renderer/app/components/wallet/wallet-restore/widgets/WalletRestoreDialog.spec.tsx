import React from 'react';
import { IntlProvider } from 'react-intl';
import { cleanup, render, screen } from '@testing-library/react';
import '@testing-library/jest-dom';
import translations from '../../../../i18n/locales/en-US.json';
import WalletRestoreDialog from './WalletRestoreDialog';

jest.mock('../../../widgets/Dialog', () => ({
  __esModule: true,
  default: ({ children }: { children: React.ReactNode }) => (
    <div>{children}</div>
  ),
}));
jest.mock('../../../widgets/DialogCloseButton', () => ({
  __esModule: true,
  default: () => null,
}));
jest.mock('../../../widgets/DialogBackButton', () => ({
  __esModule: true,
  default: () => null,
}));
jest.mock('./WalletRestoreSteps', () => ({
  __esModule: true,
  default: () => null,
}));

const warning = translations['wallet.restore.dialog.testnetFreshPhraseWarning'];

const renderDialog = (isMainnet: boolean, stepNumber?: number) => {
  global.environment.isMainnet = isMainnet;
  return render(
    <IntlProvider locale="en-US" messages={translations}>
      <WalletRestoreDialog stepNumber={stepNumber}>
        <div />
      </WalletRestoreDialog>
    </IntlProvider>
  );
};

describe('WalletRestoreDialog', () => {
  const original = global.environment.isMainnet;
  afterEach(() => {
    cleanup();
    global.environment.isMainnet = original;
  });

  it('renders the fresh recovery phrase warning on a non-mainnet network', () => {
    renderDialog(false, 1);
    expect(screen.getByText(warning)).toBeInTheDocument();
  });

  it('renders the warning on the type step', () => {
    renderDialog(false, 0);
    expect(screen.getByText(warning)).toBeInTheDocument();
  });

  it('does not render the warning on later steps', () => {
    renderDialog(false, 2);
    expect(screen.queryByText(warning)).not.toBeInTheDocument();
  });

  it('does not render the warning without a step number', () => {
    renderDialog(false);
    expect(screen.queryByText(warning)).not.toBeInTheDocument();
  });

  it('does not render the warning on mainnet', () => {
    renderDialog(true, 1);
    expect(screen.queryByText(warning)).not.toBeInTheDocument();
  });
});
