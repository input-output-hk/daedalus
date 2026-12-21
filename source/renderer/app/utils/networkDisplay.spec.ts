import {
  formatRespinDate,
  getDojoNetworkName,
  getNetworkDisplayName,
} from './networkDisplay';

const formatMessage = (message: { defaultMessage: string }) =>
  message.defaultMessage;

describe('networkDisplay', () => {
  const originalDojoNetwork = global.dojoNetwork;

  afterEach(() => {
    global.dojoNetwork = originalDojoNetwork;
  });

  describe('formatRespinDate', () => {
    it('writes the respin id as an ISO date', () => {
      expect(formatRespinDate('20261218')).toBe('2026-12-18');
    });
  });

  describe('getDojoNetworkName', () => {
    it('capitalises the name the entry gives', () => {
      global.dojoNetwork = { name: 'musashi', magic: 164, respin: '20261218' };
      expect(getDojoNetworkName()).toBe('Musashi');
    });

    it('is undefined outside a Dojo build', () => {
      global.dojoNetwork = undefined;
      expect(getDojoNetworkName()).toBeUndefined();
    });
  });

  describe('getNetworkDisplayName', () => {
    it('names the network a Dojo build runs, not the product', () => {
      global.dojoNetwork = { name: 'musashi', magic: 164, respin: '20261218' };
      expect(getNetworkDisplayName(formatMessage, 'dojo')).toBe('Musashi');
    });

    it('falls back to the product name when the entry gave no network', () => {
      global.dojoNetwork = undefined;
      expect(getNetworkDisplayName(formatMessage, 'dojo')).toBe('!!!Dojo');
    });

    it('leaves every other network as it is', () => {
      global.dojoNetwork = { name: 'musashi', magic: 164, respin: '20261218' };
      expect(getNetworkDisplayName(formatMessage, 'preprod')).toBe(
        '!!!Pre-Prod'
      );
    });
  });
});
