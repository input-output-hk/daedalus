import { bech32 } from 'bech32';
import { size } from 'lodash';
import {
  DeviceModels,
  DeviceTypes,
} from '../../../common/types/hardware-wallets.types';
import type { TransportDevice } from '../../../common/types/hardware-wallets.types';
import type { Api } from '../api';

export const repairDeviceOptions = [
  {
    value: 'ledger-flex',
    label: 'Ledger Flex',
    type: DeviceTypes.LEDGER,
    model: DeviceModels.LEDGER_FLEX,
  },
  {
    value: 'ledger-nano-s',
    label: 'Ledger Nano S',
    type: DeviceTypes.LEDGER,
    model: DeviceModels.LEDGER_NANO_S,
  },
  {
    value: 'ledger-nano-s-plus',
    label: 'Ledger Nano S Plus',
    type: DeviceTypes.LEDGER,
    model: DeviceModels.LEDGER_NANO_S_PLUS,
  },
  {
    value: 'ledger-nano-x',
    label: 'Ledger Nano X',
    type: DeviceTypes.LEDGER,
    model: DeviceModels.LEDGER_NANO_X,
  },
  {
    value: 'trezor-one',
    label: 'Trezor One',
    type: DeviceTypes.TREZOR,
    model: DeviceModels.TREZOR_ONE,
  },
  {
    value: 'trezor-t',
    label: 'Trezor Model T',
    type: DeviceTypes.TREZOR,
    model: DeviceModels.TREZOR_T,
  },
] as const;

type RepairApi = {
  ada: Pick<Api['ada'], 'getWalletAccountPublicKey'>;
  localStorage: Pick<
    Api['localStorage'],
    'getHardwareWalletsLocalData' | 'setHardwareWalletLocalData'
  >;
};

export const repairHardwareWalletPairing = async (
  api: RepairApi,
  walletId: string,
  deviceModel: string,
  isCurrentWallet: () => boolean
): Promise<void> => {
  const descriptor = repairDeviceOptions.find(
    ({ value }) => value === deviceModel
  );
  if (!descriptor || !isCurrentWallet())
    throw new Error('Hardware wallet repair is unavailable');

  const saved = await api.localStorage.getHardwareWalletsLocalData();
  if (size(saved[walletId]?.device) > 0)
    throw new Error('Hardware wallet pairing already exists');

  const encodedKey = await api.ada.getWalletAccountPublicKey(walletId);
  if (typeof encodedKey !== 'string')
    throw new Error('Invalid account public key');
  const decoded = bech32.decode(encodedKey, 1000);
  const bytes = Buffer.from(bech32.fromWords(decoded.words));
  if (decoded.prefix !== 'acct_xvk' || bytes.length !== 64)
    throw new Error('Invalid extended account public key');

  const current = await api.localStorage.getHardwareWalletsLocalData();
  if (!isCurrentWallet() || size(current[walletId]?.device) > 0)
    throw new Error('Wallet state changed during hardware wallet repair');

  const device: TransportDevice = {
    deviceType: descriptor.type,
    deviceModel: descriptor.model,
    deviceName: descriptor.label,
    deviceId: null,
    path: null,
    firmwareVersion: null,
  };
  // This recovers metadata only. Device possession is established by the
  // existing reconnect/key-matching flow, not by the selected device label.
  await api.localStorage.setHardwareWalletLocalData(walletId, {
    device,
    extendedPublicKey: {
      publicKeyHex: bytes.subarray(0, 32).toString('hex'),
      chainCodeHex: bytes.subarray(32).toString('hex'),
    },
  });
};
