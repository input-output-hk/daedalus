const globals = global as unknown as Record<string, unknown>;

const load = (
  runtime: { newsUrl?: string; newsHashUrl?: string },
  env: { NEWS_URL?: string; NEWS_HASH_URL?: string } = {}
) => {
  const saved = { ...process.env };
  delete process.env.NEWS_URL;
  delete process.env.NEWS_HASH_URL;
  Object.assign(process.env, env);
  globals.newsUrl = runtime.newsUrl;
  globals.newsHashUrl = runtime.newsHashUrl;
  try {
    let mod;
    jest.isolateModules(() => {
      // eslint-disable-next-line global-require
      mod = require('./urlsConfig');
    });
    return mod;
  } finally {
    process.env = saved;
    delete globals.newsUrl;
    delete globals.newsHashUrl;
  }
};

describe('urlsConfig newsfeed hosts', () => {
  beforeEach(() => {
    jest.spyOn(console, 'error').mockImplementation(() => undefined);
  });
  afterEach(() => {
    jest.restoreAllMocks();
  });

  it('keeps the build-time defaults when nothing is set at run time', () => {
    const config = load({});
    expect(config.NEWS_HOSTNAME).toBe('newsfeed.daedalus.io');
    expect(config.NEWS_PROTOCOL).toBe('https');
    expect(config.NEWS_PORT).toBeUndefined();
    expect(config.NEWS_PATH_PREFIX).toBe('');
    expect(config.NEWS_HASH_HOSTNAME).toBe('newsfeed.daedaluswallet.io');
    expect(config.MAINNET_NEWS_URL).toBe('newsfeed.daedalus.io');
  });

  it('keeps the build-time values when nothing is set at run time', () => {
    const config = load(
      {},
      {
        NEWS_URL: 'http://localhost:8080/daedalus/7.4/',
        NEWS_HASH_URL: 'https://hash.example',
      }
    );
    expect(config.NEWS_HOSTNAME).toBe('localhost');
    expect(config.NEWS_PROTOCOL).toBe('http');
    expect(config.NEWS_PORT).toBe(8080);
    expect(config.NEWS_PATH_PREFIX).toBe('/daedalus/7.4');
    expect(config.NEWS_HASH_HOSTNAME).toBe('hash.example');
  });

  it('follows the run-time hosts, ahead of the build-time values', () => {
    const config = load(
      {
        newsUrl: 'https://feed.daedaluswallet.io',
        newsHashUrl: 'http://hash.example:9000/h',
      },
      { NEWS_URL: 'https://other.example', NEWS_HASH_URL: 'https://x.example' }
    );
    expect(config.NEWS_HOSTNAME).toBe('feed.daedaluswallet.io');
    expect(config.NEWS_PROTOCOL).toBe('https');
    expect(config.NEWS_PORT).toBeUndefined();
    expect(config.NEWS_PATH_PREFIX).toBe('');
    expect(config.NEWS_HASH_HOSTNAME).toBe('hash.example');
    expect(config.NEWS_HASH_PROTOCOL).toBe('http');
    expect(config.NEWS_HASH_PORT).toBe(9000);
    expect(config.NEWS_HASH_PATH_PREFIX).toBe('/h');
    expect(config.MAINNET_NEWS_URL).toBe('feed.daedaluswallet.io');
    expect(config.MAINNET_NEWS_HASH_URL).toBe('hash.example');
    expect(config.ALLOWED_EXTERNAL_HOSTNAMES).toEqual(
      expect.arrayContaining(['feed.daedaluswallet.io', 'hash.example'])
    );
  });

  it.each([['ftp://feed.example'], ['not a url'], ['']])(
    'falls back to the build-time values for the invalid run-time host %p',
    (value) => {
      const config = load({ newsUrl: value, newsHashUrl: value });
      expect(config.NEWS_HOSTNAME).toBe('newsfeed.daedalus.io');
      expect(config.NEWS_HASH_HOSTNAME).toBe('newsfeed.daedaluswallet.io');
    }
  );
});
