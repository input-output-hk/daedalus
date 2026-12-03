import { bech32 } from 'bech32';
import { repairHardwareWalletPairing } from './HardwareWalletRepairService';

const encode = (prefix = 'acct_xvk', length = 64) =>
  bech32.encode(
    prefix,
    bech32.toWords(
      Buffer.from(Array.from({ length }, (_, index) => (index < 32 ? 7 : 9)))
    ),
    1000
  );

const fixture = () => ({
  ada: { getWalletAccountPublicKey: jest.fn().mockResolvedValue(encode()) },
  localStorage: {
    getHardwareWalletsLocalData: jest.fn().mockResolvedValue({}),
    setHardwareWalletLocalData: jest.fn().mockResolvedValue(undefined),
  },
});

describe('repairHardwareWalletPairing', () => {
  it.each([null, {}, { id: 'selected' }, { device: {} }])(
    'repairs an incomplete record: %j',
    async (record) => {
      const api = fixture();
      api.localStorage.getHardwareWalletsLocalData.mockResolvedValue({
        selected: record,
      });
      await expect(
        repairHardwareWalletPairing(api, 'selected', 'ledger-flex', () => true)
      ).resolves.toBeUndefined();
      expect(api.localStorage.setHardwareWalletLocalData).toHaveBeenCalledTimes(
        1
      );
    }
  );
  it.each([
    ['ledger-flex', 'ledger', 'europa'],
    ['ledger-nano-s', 'ledger', 'nanoS'],
    ['ledger-nano-s-plus', 'ledger', 'nanoSP'],
    ['ledger-nano-x', 'ledger', 'nanoX'],
    ['trezor-one', 'trezor', '1'],
    ['trezor-t', 'trezor', 'T'],
  ])(
    'recovers %s with no invented physical connection',
    async (model, type, deviceModel) => {
      const api = fixture();
      await repairHardwareWalletPairing(api, 'selected', model, () => true);
      expect(api.ada.getWalletAccountPublicKey).toHaveBeenCalledWith(
        'selected'
      );
      expect(api.localStorage.setHardwareWalletLocalData).toHaveBeenCalledTimes(
        1
      );
      expect(api.localStorage.setHardwareWalletLocalData).toHaveBeenCalledWith(
        'selected',
        {
          device: expect.objectContaining({
            deviceType: type,
            deviceModel,
            deviceId: null,
            path: null,
          }),
          extendedPublicKey: {
            publicKeyHex: '07'.repeat(32),
            chainCodeHex: '09'.repeat(32),
          },
        }
      );
    }
  );

  it.each([
    encode('acct_vk'),
    encode('acct_xvk', 32),
    'invalid',
    null,
    { key: 'invalid' },
  ])('does not persist malformed account keys: %j', async (key) => {
    const api = fixture();
    api.ada.getWalletAccountPublicKey.mockResolvedValue(key);
    await expect(
      repairHardwareWalletPairing(api, 'selected', 'ledger-flex', () => true)
    ).rejects.toThrow();
    expect(api.localStorage.setHardwareWalletLocalData).not.toHaveBeenCalled();
  });

  it('rejects unsupported device types before accessing the backend', async () => {
    const api = fixture();
    await expect(
      repairHardwareWalletPairing(api, 'selected', 'keystone', () => true)
    ).rejects.toThrow();
    expect(api.ada.getWalletAccountPublicKey).not.toHaveBeenCalled();
    expect(api.localStorage.setHardwareWalletLocalData).not.toHaveBeenCalled();
  });

  it.each([1, 2])(
    'preserves a pairing discovered on storage read %s',
    async (read) => {
      const api = fixture();
      if (read === 2)
        api.localStorage.getHardwareWalletsLocalData.mockResolvedValueOnce({});
      api.localStorage.getHardwareWalletsLocalData.mockResolvedValue({
        selected: { device: { deviceType: 'trezor' } },
      });
      await expect(
        repairHardwareWalletPairing(api, 'selected', 'ledger-flex', () => true)
      ).rejects.toThrow();
      expect(
        api.localStorage.setHardwareWalletLocalData
      ).not.toHaveBeenCalled();
    }
  );

  it('leaves other wallet records untouched', async () => {
    const api = fixture();
    const other = { other: { id: 'other', disconnected: false } };
    api.localStorage.getHardwareWalletsLocalData.mockResolvedValue(other);
    await repairHardwareWalletPairing(api, 'selected', 'trezor-t', () => true);
    expect(other).toEqual({ other: { id: 'other', disconnected: false } });
    expect(api.localStorage.setHardwareWalletLocalData.mock.calls[0][0]).toBe(
      'selected'
    );
  });

  it('aborts if the selected wallet changes during the key read', async () => {
    const api = fixture();
    let current = true;
    api.ada.getWalletAccountPublicKey.mockImplementation(async () => {
      current = false;
      return encode();
    });
    await expect(
      repairHardwareWalletPairing(api, 'selected', 'ledger-flex', () => current)
    ).rejects.toThrow();
    expect(api.localStorage.setHardwareWalletLocalData).not.toHaveBeenCalled();
  });

  it('aborts if the selected wallet changes during the final storage read', async () => {
    const api = fixture();
    let current = true;
    api.localStorage.getHardwareWalletsLocalData
      .mockResolvedValueOnce({})
      .mockImplementationOnce(async () => {
        current = false;
        return {};
      });
    await expect(
      repairHardwareWalletPairing(api, 'selected', 'ledger-flex', () => current)
    ).rejects.toThrow();
    expect(api.localStorage.setHardwareWalletLocalData).not.toHaveBeenCalled();
  });

  it.each(['read', 'key', 'write'])(
    'propagates %s failures for retry',
    async (stage) => {
      const api = fixture();
      const error = new Error('unavailable');
      if (stage === 'read')
        api.localStorage.getHardwareWalletsLocalData.mockRejectedValue(error);
      if (stage === 'key')
        api.ada.getWalletAccountPublicKey.mockRejectedValue(error);
      if (stage === 'write')
        api.localStorage.setHardwareWalletLocalData.mockRejectedValue(error);
      await expect(
        repairHardwareWalletPairing(api, 'selected', 'ledger-flex', () => true)
      ).rejects.toBe(error);
      expect(api.localStorage.setHardwareWalletLocalData).toHaveBeenCalledTimes(
        stage === 'write' ? 1 : 0
      );
    }
  );
});
