import '@testing-library/jest-dom';
import React from 'react';
import { cleanup, fireEvent, screen } from '@testing-library/react';
import createTestBed from 'tests/_utils/TestBed';
import AppUpdateOverlay from './AppUpdateOverlay';

const MAINNET_URL = 'https://daedaluswallet.io/en/download/';
const FLIGHT_URL = 'https://daedaluswallet.io/en/flight/';
const TESTNET_URL =
  'https://developers.cardano.org/en/testnets/cardano/get-started/wallet/';
const DOJO_URL = 'https://dojo.daedaluswallet.io/download/';

type Network = {
  isTestnet: boolean;
  isFlight: boolean;
  isDojo: boolean;
};

const mainnet: Network = { isTestnet: false, isFlight: false, isDojo: false };

const openManualUpdateLink = (network: Network) => {
  const onExternalLinkClick = jest.fn();
  createTestBed(
    <AppUpdateOverlay
      update={{ content: 'Update notes' }}
      onClose={jest.fn()}
      downloadTimeLeft=""
      totalDownloaded=""
      totalDownloadSize=""
      availableAppVersion="2.0.0"
      currentAppVersion="1.0.0"
      downloadProgress={0}
      isUpdateDownloaded={false}
      isAutomaticUpdateFailed
      isWaitingToQuitDaedalus={false}
      installationProgress={0}
      isLinux={false}
      onInstallUpdate={jest.fn()}
      onExternalLinkClick={onExternalLinkClick}
      onPostponeUpdate={jest.fn()}
      {...network}
    />
  );
  fireEvent.click(
    screen.getByRole('button', {
      name: 'Follow instructions and manually update',
    })
  );
  return onExternalLinkClick;
};

describe('AppUpdateOverlay', () => {
  afterEach(() => cleanup());

  it('opens the mainnet download page on a mainnet build', () => {
    const onClick = openManualUpdateLink(mainnet);
    expect(onClick).toHaveBeenCalledWith(MAINNET_URL);
  });

  it('opens the Flight page on a Flight build', () => {
    const onClick = openManualUpdateLink({ ...mainnet, isFlight: true });
    expect(onClick).toHaveBeenCalledWith(FLIGHT_URL);
  });

  it('opens the testnet page on a testnet build', () => {
    const onClick = openManualUpdateLink({ ...mainnet, isTestnet: true });
    expect(onClick).toHaveBeenCalledWith(TESTNET_URL);
  });

  it('opens the Dojo download page on a Dojo build', () => {
    const onClick = openManualUpdateLink({ ...mainnet, isDojo: true });
    expect(onClick).toHaveBeenCalledWith(DOJO_URL);
  });

  it('opens the Dojo download page when a Dojo build is also flagged as testnet', () => {
    const onClick = openManualUpdateLink({
      ...mainnet,
      isDojo: true,
      isTestnet: true,
    });
    expect(onClick).toHaveBeenCalledWith(DOJO_URL);
  });

  it('opens the Dojo download page when a Dojo build is also flagged as Flight', () => {
    const onClick = openManualUpdateLink({
      ...mainnet,
      isDojo: true,
      isFlight: true,
    });
    expect(onClick).toHaveBeenCalledWith(DOJO_URL);
  });
});
