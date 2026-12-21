import type { Environment } from '../common/types/environment.types';

describe('environment selected by the shortcut configuration', () => {
  const originalEnv = process.env;

  beforeEach(() => {
    jest.resetModules();
    process.env = {
      ...originalEnv,
      NODE_ENV: 'production',
      NETWORK: 'mainnet',
    };
    delete process.env.DAEDALUS_NETWORK_NAME;
    delete process.env.DAEDALUS_IS_DOJO;
    delete process.env.DAEDALUS_DOJO_NETWORK_NAME;
    delete process.env.DAEDALUS_DOJO_NETWORK_MAGIC;
    delete process.env.DAEDALUS_DOJO_RESPIN;
  });

  afterEach(() => {
    process.env = originalEnv;
    jest.resetModules();
  });

  const load = (): Environment => require('./environment').environment;

  it.each(['preview', 'preprod'])(
    'uses the existing runtime %s network instead of the shared build network',
    (network) => {
      process.env.DAEDALUS_NETWORK_NAME = network;
      const environment = load();
      expect(environment.network).toBe(network);
      expect(environment.isPreview).toBe(network === 'preview');
      expect(environment.isPreprod).toBe(network === 'preprod');
      expect(environment.isMainnet).toBe(false);
    }
  );

  it('keeps Flight on mainnet when its configuration selects mainnet', () => {
    process.env.NETWORK = 'preprod';
    process.env.DAEDALUS_NETWORK_NAME = 'mainnet';
    process.env.DAEDALUS_IS_FLIGHT = 'true';
    const environment = load();
    expect(environment.network).toBe('mainnet');
    expect(environment.isMainnet).toBe(true);
    expect(environment.isPreprod).toBe(false);
  });

  it('preserves standalone Mainnet', () => {
    process.env.DAEDALUS_NETWORK_NAME = 'mainnet';
    expect(load().isMainnet).toBe(true);
  });

  it.each(['preprod', 'mainnet-flight'])(
    'preserves the %s build fallback without a runtime network',
    (network) => {
      process.env.NETWORK = network;
      expect(load().network).toBe(
        network === 'mainnet-flight' ? 'mainnet' : network
      );
    }
  );

  it('identifies a Dojo build by its flag and turns analytics off for it', () => {
    process.env.NETWORK = 'dojo';
    process.env.DAEDALUS_IS_DOJO = 'true';
    const environment = load();
    expect(environment.network).toBe('dojo');
    expect(environment.isDojo).toBe(true);
    expect(environment.isMainnet).toBe(false);
    expect(environment.analyticsFeatureEnabled).toBe(false);
  });

  it('does not take the network id for a Dojo build', () => {
    process.env.NETWORK = 'dojo';
    delete process.env.DAEDALUS_IS_DOJO;
    const environment = load();
    expect(environment.network).toBe('dojo');
    expect(environment.isDojo).toBe(false);
    expect(environment.analyticsFeatureEnabled).toBe(true);
  });

  it('identifies a Dojo build whatever network it runs', () => {
    process.env.NETWORK = 'preview';
    process.env.DAEDALUS_IS_DOJO = 'true';
    const environment = load();
    expect(environment.network).toBe('preview');
    expect(environment.isDojo).toBe(true);
    expect(environment.analyticsFeatureEnabled).toBe(false);
  });

  it.each(['mainnet', 'preprod', 'preview'])(
    'keeps analytics on for %s',
    (network) => {
      process.env.NETWORK = network;
      const environment = load();
      expect(environment.isDojo).toBe(false);
      expect(environment.analyticsFeatureEnabled).toBe(true);
    }
  );

  it('preserves the development fallback without either network variable', () => {
    delete process.env.NETWORK;
    expect(load().isDevelopment).toBe(true);
  });
});
