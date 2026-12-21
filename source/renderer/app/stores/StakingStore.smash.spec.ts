import StakingStore from './StakingStore';
import { SMASH_SERVERS_LIST } from '../config/stakingConfig';
import type { Api } from '../api';
import type { ActionsMap } from '../actions';
import type { AnalyticsTracker } from '../analytics';

const IOHK_URL = 'https://smash.example.org';

const buildStore = (walletSetting: string | undefined, local?: string) => {
  const getSmashSettings = jest.fn().mockResolvedValue(walletSetting);
  const updateSmashSettings = jest.fn().mockResolvedValue(undefined);
  const getSmashServer = jest.fn().mockResolvedValue(local);
  const setSmashServer = jest.fn().mockResolvedValue(undefined);
  const store = new StakingStore(
    {
      ada: { getSmashSettings, updateSmashSettings },
      localStorage: { getSmashServer, setSmashServer },
    } as unknown as Api,
    {} as ActionsMap,
    { sendEvent: jest.fn() } as unknown as AnalyticsTracker
  );
  return { store, updateSmashSettings, setSmashServer };
};

describe('StakingStore SMASH settings', () => {
  const originalUrl = SMASH_SERVERS_LIST.iohk.url;

  afterEach(() => {
    SMASH_SERVERS_LIST.iohk.url = originalUrl;
    delete (global as any).isDojo;
  });

  describe('in a Dojo build without an IOHK SMASH server', () => {
    beforeEach(() => {
      (global as any).isDojo = true;
      SMASH_SERVERS_LIST.iohk.url = undefined;
    });

    it.each([[undefined], ['none']])(
      'writes direct and records it for a wallet setting of %p',
      async (setting) => {
        const { store, updateSmashSettings, setSmashServer } =
          buildStore(setting);
        await store._getSmashSettingsRequest();
        expect(updateSmashSettings).toHaveBeenCalledWith('direct');
        expect(setSmashServer).toHaveBeenCalledWith('direct');
        expect(store.smashServerUrl).toBe('direct');
        expect(store.smashServerLoading).toBe(false);
      }
    );

    it('records direct once, so the next start leaves it alone', async () => {
      const first = buildStore('direct');
      await first.store._getSmashSettingsRequest();
      expect(first.setSmashServer).toHaveBeenCalledWith('direct');

      const next = buildStore('direct', 'direct');
      await next.store._getSmashSettingsRequest();
      expect(next.updateSmashSettings).not.toHaveBeenCalled();
      expect(next.setSmashServer).not.toHaveBeenCalled();
      expect(next.store.smashServerUrl).toBe('direct');
    });

    it('keeps a custom server', async () => {
      const { store, updateSmashSettings, setSmashServer } = buildStore(
        'https://custom.example.org',
        'https://custom.example.org'
      );
      await store._getSmashSettingsRequest();
      expect(updateSmashSettings).not.toHaveBeenCalled();
      expect(setSmashServer).not.toHaveBeenCalled();
      expect(store.smashServerUrl).toBe('https://custom.example.org');
    });
  });

  describe('in a build that is not Dojo and has no IOHK SMASH URL', () => {
    beforeEach(() => {
      SMASH_SERVERS_LIST.iohk.url = undefined;
    });

    it.each([[undefined], ['none']])(
      'writes the unset IOHK server and records nothing for a wallet setting of %p',
      async (setting) => {
        const { store, updateSmashSettings, setSmashServer } =
          buildStore(setting);
        await store._getSmashSettingsRequest();
        expect(updateSmashSettings).toHaveBeenCalledWith(undefined);
        expect(setSmashServer).not.toHaveBeenCalled();
      }
    );

    it('replaces direct that the user did not choose', async () => {
      const { store, updateSmashSettings } = buildStore('direct');
      await store._getSmashSettingsRequest();
      expect(updateSmashSettings).toHaveBeenCalledWith(undefined);
    });
  });

  describe('in a build that is not Dojo and has an IOHK SMASH URL', () => {
    beforeEach(() => {
      SMASH_SERVERS_LIST.iohk.url = IOHK_URL;
    });

    it.each([[undefined], ['none']])(
      'writes the IOHK server for a wallet setting of %p',
      async (setting) => {
        const { store, updateSmashSettings, setSmashServer } =
          buildStore(setting);
        await store._getSmashSettingsRequest();
        expect(updateSmashSettings).toHaveBeenCalledWith(IOHK_URL);
        expect(setSmashServer).not.toHaveBeenCalled();
        expect(store.smashServerUrl).toBe(IOHK_URL);
      }
    );

    it('replaces direct that the user did not choose', async () => {
      const { store, updateSmashSettings } = buildStore('direct');
      await store._getSmashSettingsRequest();
      expect(updateSmashSettings).toHaveBeenCalledWith(IOHK_URL);
      expect(store.smashServerUrl).toBe(IOHK_URL);
    });

    it('keeps direct that the user chose', async () => {
      const { store, updateSmashSettings } = buildStore('direct', 'direct');
      await store._getSmashSettingsRequest();
      expect(updateSmashSettings).not.toHaveBeenCalled();
      expect(store.smashServerUrl).toBe('direct');
    });
  });
});
