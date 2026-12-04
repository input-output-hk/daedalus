import React from 'react';
import { Provider } from 'mobx-react';
import { observable, runInAction } from 'mobx';
import { IntlProvider } from 'react-intl';
import {
  act,
  cleanup,
  fireEvent,
  render,
  screen,
  waitFor,
} from '@testing-library/react';
import '@testing-library/jest-dom';
import { bech32 } from 'bech32';
import StoryDecorator from '../../../../../../storybook/stories/_support/StoryDecorator';
import SetWalletPassword from './SetWalletPassword';
import HardwareWalletsStore from '../../../stores/HardwareWalletsStore';
import translations from '../../../i18n/locales/en-US.json';
import type { Api } from '../../../api';
import type { StoresMap } from '../../../stores';
import type { ActionsMap } from '../../../actions';
import type { AnalyticsTracker } from '../../../analytics';

jest.mock('@trezor/connect', () => ({}));
jest.mock('../../../utils/logging', () => ({
  logger: {
    debug: jest.fn(),
    info: jest.fn(),
    warn: jest.fn(),
    error: jest.fn(),
  },
}));

const encodedKey = bech32.encode(
  'acct_xvk',
  bech32.toWords(Buffer.alloc(64, 7)),
  1000
);

const fixture = (canRepairHardwareWallet = true) => {
  const request = jest.fn();
  const api = {
    ada: {
      selectCoins: request,
      submitHardwareTransaction: request,
      getPublicKey: request,
      constructAddress: request,
      getWalletAccountPublicKey: jest.fn().mockResolvedValue(encodedKey),
    },
    localStorage: {
      getHardwareWalletsLocalData: jest.fn().mockResolvedValue({}),
      setHardwareWalletLocalData: jest.fn().mockResolvedValue(undefined),
      unsetHardwareWalletLocalData: request,
      getHardwareWalletDevices: request,
      setHardwareWalletDevice: request,
      overrideHardwareWalletDevices: request,
      unsetHardwareWalletDevice: request,
      unsetHardwareWalletDevicesAll: request,
      unsetHardwareWalletLocalDataAll: request,
    },
  };
  const hardwareWallets = new HardwareWalletsStore(
    api as unknown as Api,
    {} as ActionsMap,
    {} as AnalyticsTracker
  );
  const wallets = observable({
    active: {
      id: 'selected',
      name: 'Recovered wallet',
      isLegacy: false,
      hasPassword: false,
      isHardwareWallet: false,
    },
    refreshWalletsData: jest.fn().mockResolvedValue(undefined),
  });
  const stores = { wallets, hardwareWallets };
  hardwareWallets.configure(stores as unknown as StoresMap);
  const onSetWalletPassword = jest.fn();
  render(
    <StoryDecorator>
      <IntlProvider locale="en-US" messages={translations}>
        <Provider stores={stores}>
          <SetWalletPassword
            canRepairHardwareWallet={canRepairHardwareWallet}
            isSetWalletPasswordDialogOpen={false}
            onSetWalletPassword={onSetWalletPassword}
          />
        </Provider>
      </IntlProvider>
    </StoryDecorator>
  );
  return { api, hardwareWallets, wallets, onSetWalletPassword };
};

const openRepair = () =>
  fireEvent.click(
    screen.getByRole('button', {
      name: 'Was this a hardware wallet? Repair it',
    })
  );
const chooseFlex = () => {
  fireEvent.click(screen.getByPlaceholderText('Select your device'));
  fireEvent.click(screen.getByText('Ledger Flex'));
};

afterEach(cleanup);

describe('SetWalletPassword hardware repair', () => {
  it('keeps the model list closed after an option click completes', () => {
    fixture();
    openRepair();
    const input = screen.getByPlaceholderText('Select your device');
    fireEvent.click(input);
    const option = screen.getByText('Ledger Flex');
    const select = option.closest('.isOpen');
    expect(select).not.toBeNull();
    // Dispatch outside act so native label activation runs after React's click update.
    option.dispatchEvent(new MouseEvent('click', { bubbles: true }));
    expect(input).toHaveValue('Ledger Flex');
    expect(select).not.toHaveClass('isOpen');
  });

  it('requires a choice and runs the real repair operation for the selected wallet', async () => {
    const { api, wallets } = fixture();
    openRepair();
    const repair = screen.getByRole('button', {
      name: 'Repair hardware wallet',
    });
    expect(repair).toBeDisabled();
    expect(screen.getByPlaceholderText('Select your device')).toHaveValue('');
    chooseFlex();
    fireEvent.click(repair);
    await waitFor(() =>
      expect(
        screen.queryByPlaceholderText('Select your device')
      ).not.toBeInTheDocument()
    );
    expect(api.localStorage.setHardwareWalletLocalData).toHaveBeenCalledWith(
      'selected',
      expect.objectContaining({
        device: expect.objectContaining({
          deviceType: 'ledger',
          deviceModel: 'europa',
        }),
      })
    );
    expect(wallets.refreshWalletsData).not.toHaveBeenCalled();
  });

  it('reports a saved pairing as successful when the metadata refresh fails', async () => {
    const { api, hardwareWallets } = fixture();
    jest
      .spyOn(hardwareWallets, '_refreshHardwareWalletsLocalData')
      .mockRejectedValue(new Error('refresh unavailable'));
    await expect(
      hardwareWallets.repairHardwareWallet('selected', 'ledger-flex')
    ).resolves.toBeUndefined();
    expect(api.localStorage.setHardwareWalletLocalData).toHaveBeenCalledTimes(
      1
    );
    expect(hardwareWallets.isRepairingHardwareWallet).toBe(false);
  });

  it.each([undefined, null, ''])(
    'does not erase pairings when a device ID is missing: %j',
    async (deviceId) => {
      const { api, hardwareWallets } = fixture();
      await hardwareWallets._unsetHardwareWalletDevice({ deviceId });
      expect(
        api.localStorage.unsetHardwareWalletLocalDataAll
      ).not.toHaveBeenCalled();
      expect(api.localStorage.unsetHardwareWalletDevice).not.toHaveBeenCalled();
    }
  );

  it('removes only the named device and refreshes device metadata', async () => {
    const { api, hardwareWallets } = fixture();
    api.localStorage.unsetHardwareWalletDevice.mockResolvedValue(undefined);
    const remove = jest.spyOn(
      hardwareWallets.unsetHardwareWalletDeviceRequest,
      'execute'
    );
    const removeAll = jest.spyOn(
      hardwareWallets.unsetHardwareWalletLocalDataAllRequest,
      'execute'
    );
    const refresh = jest
      .spyOn(hardwareWallets, '_refreshHardwareWalletDevices')
      .mockResolvedValue(undefined);
    await hardwareWallets._unsetHardwareWalletDevice({
      deviceId: 'one-device',
    });
    expect(remove).toHaveBeenCalledWith('one-device');
    expect(removeAll).not.toHaveBeenCalled();
    expect(refresh).toHaveBeenCalledTimes(1);
  });

  it('cancels without reading keys or writing metadata', () => {
    const { api } = fixture();
    openRepair();
    fireEvent.click(screen.getByRole('button', { name: 'Cancel' }));
    expect(
      screen.queryByPlaceholderText('Select your device')
    ).not.toBeInTheDocument();
    expect(api.ada.getWalletAccountPublicKey).not.toHaveBeenCalled();
    expect(api.localStorage.setHardwareWalletLocalData).not.toHaveBeenCalled();
  });

  it('keeps the existing password action and hides repair for legacy wallets', () => {
    const { onSetWalletPassword } = fixture(false);
    expect(
      screen.queryByRole('button', { name: /Repair it/ })
    ).not.toBeInTheDocument();
    fireEvent.click(screen.getByRole('button', { name: 'Set a password' }));
    expect(onSetWalletPassword).toHaveBeenCalledTimes(1);
  });

  it('shows a localized error and permits retry after a failed backend read', async () => {
    const { api, hardwareWallets } = fixture();
    api.ada.getWalletAccountPublicKey.mockRejectedValueOnce(
      new Error('private backend detail')
    );
    openRepair();
    chooseFlex();
    fireEvent.click(
      screen.getByRole('button', { name: 'Repair hardware wallet' })
    );
    expect(await screen.findByRole('alert')).toHaveTextContent(
      'Unable to repair this wallet.'
    );
    expect(
      screen.queryByText('private backend detail')
    ).not.toBeInTheDocument();
    expect(hardwareWallets.isRepairingHardwareWallet).toBe(false);
    fireEvent.click(
      screen.getByRole('button', { name: 'Repair hardware wallet' })
    );
    await waitFor(() =>
      expect(api.localStorage.setHardwareWalletLocalData).toHaveBeenCalledTimes(
        1
      )
    );
  });

  it('blocks duplicate submissions and cancellation during recovery', async () => {
    const { api, hardwareWallets } = fixture();
    let resolveKey!: (key: string) => void;
    api.ada.getWalletAccountPublicKey.mockImplementation(
      () =>
        new Promise((resolve) => {
          resolveKey = resolve;
        })
    );
    openRepair();
    chooseFlex();
    fireEvent.click(
      screen.getByRole('button', { name: 'Repair hardware wallet' })
    );
    await waitFor(() =>
      expect(api.ada.getWalletAccountPublicKey).toHaveBeenCalledTimes(1)
    );
    expect(screen.getByRole('button', { name: 'Cancel' })).toBeDisabled();
    expect(screen.getByPlaceholderText('Select your device')).toBeDisabled();
    fireEvent.click(
      screen.getByRole('button', { name: 'Repair hardware wallet' })
    );
    await expect(
      hardwareWallets.repairHardwareWallet('selected', 'ledger-flex')
    ).rejects.toThrow('already running');
    await act(async () => {
      resolveKey(encodedKey);
    });
    await waitFor(() =>
      expect(hardwareWallets.isRepairingHardwareWallet).toBe(false)
    );
    expect(api.localStorage.setHardwareWalletLocalData).toHaveBeenCalledTimes(
      1
    );
  });

  it('closes and prevents persistence when switching wallets during recovery', async () => {
    const { api, wallets, hardwareWallets } = fixture();
    let resolveKey!: (key: string) => void;
    api.ada.getWalletAccountPublicKey.mockImplementation(
      () =>
        new Promise((resolve) => {
          resolveKey = resolve;
        })
    );
    openRepair();
    chooseFlex();
    fireEvent.click(
      screen.getByRole('button', { name: 'Repair hardware wallet' })
    );
    await waitFor(() =>
      expect(api.ada.getWalletAccountPublicKey).toHaveBeenCalledTimes(1)
    );
    act(() =>
      runInAction(() => {
        wallets.active.id = 'other';
      })
    );
    expect(
      screen.queryByPlaceholderText('Select your device')
    ).not.toBeInTheDocument();
    await act(async () => {
      resolveKey(encodedKey);
    });
    await waitFor(() =>
      expect(hardwareWallets.isRepairingHardwareWallet).toBe(false)
    );
    expect(api.localStorage.setHardwareWalletLocalData).not.toHaveBeenCalled();
  });
});
