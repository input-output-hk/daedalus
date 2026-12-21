describe('main config newsfeed hosts', () => {
  const originalEnv = process.env;

  beforeEach(() => {
    jest.resetModules();
    process.env = {
      ...originalEnv,
      NETWORK: 'mainnet',
      DAEDALUS_CLUSTER: 'mainnet',
    };
    delete process.env.DAEDALUS_NEWS_URL;
    delete process.env.DAEDALUS_NEWS_HASH_URL;
  });

  afterEach(() => {
    process.env = originalEnv;
    jest.resetModules();
  });

  const load = () => {
    jest.doMock('electron', () => ({
      app: { getPath: () => '/tmp', getVersion: () => '0.0.0' },
      dialog: {},
    }));
    jest.doMock('./utils/config', () => ({
      ...(jest.requireActual('./utils/config') as object),
      readDappRuntimeConfig: () => ({
        cip30Enabled: false,
        dappBrowserPolicy: { revision: 1, globalEnabled: false },
      }),
    }));
    return require('./config');
  };

  it('exposes no newsfeed host when none is set', () => {
    const config = load();
    expect(config.newsUrl).toBeUndefined();
    expect(config.newsHashUrl).toBeUndefined();
  });

  it('exposes the hosts the launcher sets', () => {
    process.env.DAEDALUS_NEWS_URL = 'https://feed.daedaluswallet.io';
    process.env.DAEDALUS_NEWS_HASH_URL = 'https://hash.daedaluswallet.io';
    const config = load();
    expect(config.newsUrl).toBe('https://feed.daedaluswallet.io');
    expect(config.newsHashUrl).toBe('https://hash.daedaluswallet.io');
  });

  it('drops a host that is not an http or https URL', () => {
    process.env.DAEDALUS_NEWS_URL = 'ftp://feed.example';
    process.env.DAEDALUS_NEWS_HASH_URL = 'not a url';
    const config = load();
    expect(config.newsUrl).toBeUndefined();
    expect(config.newsHashUrl).toBeUndefined();
  });
});
