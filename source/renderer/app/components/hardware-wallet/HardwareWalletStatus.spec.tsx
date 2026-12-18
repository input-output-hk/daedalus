import React from 'react';
import { IntlProvider } from 'react-intl';
import { cleanup, render, screen } from '@testing-library/react';
import '@testing-library/jest-dom';
import HardwareWalletStatus from './HardwareWalletStatus';
import { HwDeviceStatuses } from '../../domains/Wallet';
import en from '../../i18n/locales/en-US.json';
import ja from '../../i18n/locales/ja-JP.json';

const messageId = 'wallet.hardware.deviceStatus.trezor_transport_failure';

describe('Trezor USB connection guidance', () => {
  afterEach(cleanup);

  it.each([
    ['en-US', en],
    ['ja-JP', ja],
  ] as const)(
    'renders USB recovery steps without an installation link in %s',
    (locale, messages) => {
      const { container } = render(
        <IntlProvider locale={locale} messages={messages}>
          <HardwareWalletStatus
            hwDeviceStatus={HwDeviceStatuses.TREZOR_TRANSPORT_FAILURE}
            isTrezor
            onExternalLinkClick={jest.fn()}
          />
        </IntlProvider>
      );
      expect(screen.getByText(messages[messageId])).toBeVisible();
      expect(container.textContent).not.toMatch(/Bridge/);
      expect(container.querySelector('a')).toBeNull();
    }
  );
});
