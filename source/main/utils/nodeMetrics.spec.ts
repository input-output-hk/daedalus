/** @jest-environment node */
import http from 'http';
import type { AddressInfo } from 'net';
import path from 'path';
import {
  createNodeMetricsReader,
  expandPlaceholders,
  fetchNodeMetrics,
  parseNodeMetrics,
  readMaxBlockBodySize,
  readNodeMetricsSettings,
} from './nodeMetrics';

// Lines as an 11.3.0 node on Musashi serves them.
const EXPOSITION = [
  '# TYPE cardano_node_metrics_cumulativeTxs_counter counter',
  'cardano_node_metrics_cumulativeTxs_counter 601861',
  'cardano_node_metrics_cumulativeTxBytes_counter 1044530054',
  'cardano_node_metrics_blockNum_int 12491',
  'cardano_node_metrics_slotNum_int 267969',
  'cardano_node_metrics_epoch_int 15',
  'cardano_node_metrics_slotInEpoch_int 10850',
  'cardano_node_metrics_blockfetchclient_blocksize_int 26302',
  'cardano_node_metrics_blockfetchclient_blockdelay_real 0.693203467',
  'cardano_node_metrics_blockfetchclient_blockdelay_cdfOne_real 0.9212962962962963',
  'cardano_node_metrics_blockfetchclient_blockdelay_cdfThree_real 0.9981481481481481',
  'cardano_node_metrics_blockfetchclient_blockdelay_cdfFive_real 0.9990740740740741',
  'cardano_node_metrics_leiosFetchBodyGoodBytes_counter 35662573',
  'cardano_node_metrics_leiosFetchTxsGoodBytes_counter 659328780',
  'cardano_node_metrics_node_start_time_int 1797772554',
  'cardano_node_metrics_leiosDbVolatileEbs_int 105',
  'cardano_node_metrics_leiosDbImmutableEbs_int 2224',
  'cardano_node_metrics_leiosDbCopiedEbs_int 2224',
  'cardano_node_metrics_txsInMempool_int 3522',
  'cardano_node_metrics_tipBlock{hash="71eb",parent_hash="654f"} 1',
  'cardano_node_metrics_cardano_build_info{version="11.2.4"} 1',
  '',
].join('\n');

describe('parseNodeMetrics', () => {
  it('reads the metrics the pulse uses by their short names', () => {
    expect(parseNodeMetrics(EXPOSITION)).toEqual({
      cumulativeTxs: 601861,
      cumulativeTxBytes: 1044530054,
      blockNum: 12491,
      slotNum: 267969,
      epoch: 15,
      slotInEpoch: 10850,
      blockfetchclient_blocksize: 26302,
      blockfetchclient_blockdelay: 0.693203467,
      blockfetchclient_blockdelay_cdfOne: 0.9212962962962963,
      blockfetchclient_blockdelay_cdfThree: 0.9981481481481481,
      blockfetchclient_blockdelay_cdfFive: 0.9990740740740741,
      leiosFetchBodyGoodBytes: 35662573,
      leiosFetchTxsGoodBytes: 659328780,
      leiosDbVolatileEbs: 105,
      leiosDbImmutableEbs: 2224,
      txsInMempool: 3522,
      node_start_time: 1797772554,
    });
  });

  it('skips labelled series, other names, comments and values that are not numbers', () => {
    expect(
      parseNodeMetrics(
        [
          'cardano_node_metrics_blockNum_int{peer="a"} 3',
          'cardano_node_metrics_blockNumber_int 4',
          'blockNum 5',
          '# cardano_node_metrics_blockNum_int 6',
          'cardano_node_metrics_cumulativeTxs_counter NaN',
          'cardano_node_metrics_cumulativeTxBytes_counter +Inf',
          'cardano_node_metrics_slotNum_int',
          '  cardano_node_metrics_node_start_time_int   1797772554  1700000000000',
        ].join('\r\n')
      )
    ).toEqual({ node_start_time: 1797772554 });
  });
});

// A `${NAME}` placeholder as the launcher configuration writes it.
const placeholder = (name: string) => `\${${name}}`;

describe('expandPlaceholders', () => {
  it('expands names from the environment and unset names to nothing', () => {
    expect(
      expandPlaceholders(
        `${placeholder('ENTRYPOINT_DIR')}/config/${placeholder('MISSING')}config.json`,
        { ENTRYPOINT_DIR: '/opt/dojo' }
      )
    ).toBe('/opt/dojo/config/config.json');
  });
});

const files = (contents: Record<string, string>) => {
  const byPath = new Map(
    Object.entries(contents).map(([key, value]) => [path.resolve(key), value])
  );
  return (filePath: string): string => {
    const resolved = path.resolve(filePath);
    if (!byPath.has(resolved)) throw new Error(`ENOENT ${filePath}`);
    return byPath.get(resolved);
  };
};

const launcherConfig = (node: Record<string, unknown>) =>
  JSON.stringify({ node: { exe: 'cardano-node', ...node } });

describe('readNodeMetricsSettings', () => {
  it('reads the metrics port and the expanded --config argument', () => {
    expect(
      readNodeMetricsSettings(
        '/opt/dojo/daedalus-config.json',
        { DAEDALUS_INSTALL_DIRECTORY: '/opt/dojo' },
        files({
          '/opt/dojo/daedalus-config.json': launcherConfig({
            metrics_port: 12835,
            args: [
              'run',
              '--config',
              `${placeholder('DAEDALUS_INSTALL_DIRECTORY')}/config.yaml`,
              '--topology',
              'topology.yaml',
            ],
          }),
        })
      )
    ).toEqual({ port: 12835, nodeConfigPath: '/opt/dojo/config.yaml' });
  });

  it('gives no port when the configuration names none or names an invalid one', () => {
    const read = (metricsPort: unknown) =>
      readNodeMetricsSettings(
        '/c.json',
        {},
        files({ '/c.json': launcherConfig({ metrics_port: metricsPort }) })
      ).port;
    expect(read(undefined)).toBeNull();
    expect(read('12835')).toBeNull();
    expect(read(0)).toBeNull();
    expect(read(65536)).toBeNull();
    expect(read(12.5)).toBeNull();
  });

  it('gives no node configuration when the argument is missing or relative', () => {
    const read = (args: unknown) =>
      readNodeMetricsSettings(
        '/c.json',
        {},
        files({ '/c.json': launcherConfig({ metrics_port: 1, args }) })
      ).nodeConfigPath;
    expect(read(['run'])).toBeNull();
    expect(read(['run', '--config'])).toBeNull();
    expect(read(['run', '--config', 'config.yaml'])).toBeNull();
    expect(read('run --config /config.yaml')).toBeNull();
  });

  it('gives nothing for a missing, relative or unreadable configuration file', () => {
    const none = { port: null, nodeConfigPath: null };
    expect(readNodeMetricsSettings(undefined, {}, files({}))).toEqual(none);
    expect(readNodeMetricsSettings('c.json', {}, files({}))).toEqual(none);
    expect(readNodeMetricsSettings('/c.json', {}, files({}))).toEqual(none);
    expect(
      readNodeMetricsSettings('/c.json', {}, files({ '/c.json': '{' }))
    ).toEqual(none);
    expect(
      readNodeMetricsSettings('/c.json', {}, files({ '/c.json': '[]' }))
    ).toEqual(none);
  });
});

describe('readMaxBlockBodySize', () => {
  it('reads the limit from the Shelley genesis beside the node configuration', () => {
    expect(
      readMaxBlockBodySize(
        '/opt/dojo/config/config.json',
        files({
          '/opt/dojo/config/config.json': JSON.stringify({
            ShelleyGenesisFile: 'shelley-genesis.json',
          }),
          '/opt/dojo/config/shelley-genesis.json': JSON.stringify({
            slotLength: 1,
            protocolParams: { maxBlockBodySize: 90112 },
          }),
        })
      )
    ).toBe(90112);
  });

  it('follows an absolute genesis path', () => {
    expect(
      readMaxBlockBodySize(
        '/a/config.json',
        files({
          '/a/config.json': JSON.stringify({
            ShelleyGenesisFile: '/nix/store/x-genesis.json',
          }),
          '/nix/store/x-genesis.json': JSON.stringify({
            protocolParams: { maxBlockBodySize: 65536 },
          }),
        })
      )
    ).toBe(65536);
  });

  it('gives nothing when any step fails', () => {
    expect(readMaxBlockBodySize(null, files({}))).toBeNull();
    expect(readMaxBlockBodySize('/a/config.json', files({}))).toBeNull();
    expect(
      readMaxBlockBodySize(
        '/a/config.json',
        files({ '/a/config.json': 'ShelleyGenesisFile: g.json' })
      )
    ).toBeNull();
    expect(
      readMaxBlockBodySize(
        '/a/config.json',
        files({
          '/a/config.json': JSON.stringify({ ShelleyGenesisFile: 'g.json' }),
          '/a/g.json': JSON.stringify({ protocolParams: {} }),
        })
      )
    ).toBeNull();
    expect(
      readMaxBlockBodySize(
        '/a/config.json',
        files({
          '/a/config.json': JSON.stringify({ ShelleyGenesisFile: 'g.json' }),
          '/a/g.json': JSON.stringify({
            protocolParams: { maxBlockBodySize: -1 },
          }),
        })
      )
    ).toBeNull();
  });
});

describe('fetchNodeMetrics', () => {
  let server: http.Server;
  let respond: (response: http.ServerResponse) => void;
  let requestedPath: string | undefined;
  let port: number;

  beforeEach(async () => {
    server = http.createServer((request, response) => {
      requestedPath = request.url;
      respond(response);
    });
    await new Promise<void>((resolve) =>
      server.listen(0, '127.0.0.1', resolve)
    );
    ({ port } = server.address() as AddressInfo);
  });

  afterEach(async () => {
    await new Promise((resolve) => server.close(resolve));
  });

  it('reads the metrics page from loopback', async () => {
    respond = (response) => response.end(EXPOSITION);
    await expect(fetchNodeMetrics(port)).resolves.toBe(EXPOSITION);
    expect(requestedPath).toBe('/metrics');
  });

  it('rejects any status but 200', async () => {
    respond = (response) => {
      response.statusCode = 404;
      response.end('not here');
    };
    await expect(fetchNodeMetrics(port)).rejects.toThrow('status 404');
  });

  it('rejects a body over the size cap', async () => {
    respond = (response) => response.end('x'.repeat(2048));
    await expect(fetchNodeMetrics(port, { maxBytes: 1024 })).rejects.toThrow(
      'too large'
    );
  });

  it('rejects a node that does not answer in time', async () => {
    respond = () => undefined;
    await expect(fetchNodeMetrics(port, { timeoutMs: 50 })).rejects.toThrow(
      'timed out'
    );
  });
});

describe('createNodeMetricsReader', () => {
  const config = files({
    '/c.json': launcherConfig({
      metrics_port: 12835,
      args: ['run', '--config', '/n/config.json'],
    }),
    '/n/config.json': JSON.stringify({ ShelleyGenesisFile: 'g.json' }),
    '/n/g.json': JSON.stringify({
      protocolParams: { maxBlockBodySize: 90112 },
    }),
  });

  it('returns the parsed metrics with the block body limit and the time of the reading', async () => {
    const fetchMetrics = jest.fn().mockResolvedValue(EXPOSITION);
    const read = createNodeMetricsReader({
      configPath: '/c.json',
      env: {},
      readFile: config,
      fetchMetrics,
      now: () => 42,
    });
    await expect(read()).resolves.toMatchObject({
      status: 'ok',
      takenAt: 42,
      maxBlockBodySize: 90112,
      metrics: { blockNum: 12491 },
    });
    expect(fetchMetrics).toHaveBeenCalledWith(12835);
  });

  const withGenesis = (genesis: Record<string, unknown>) =>
    files({
      '/c.json': launcherConfig({
        metrics_port: 12835,
        args: ['run', '--config', '/n/config.json'],
      }),
      '/n/config.json': JSON.stringify({ ShelleyGenesisFile: 'g.json' }),
      '/n/g.json': JSON.stringify({
        systemStart: '2026-12-18T00:00:00Z',
        ...genesis,
      }),
    });

  it.each([
    ['a slot of one second', { slotLength: 1 }, 19],
    ['a slot of two seconds', { slotLength: 2 }, -402921],
    ['no slot length', {}, null],
    ['no start time', { slotLength: 1, systemStart: 'soon' }, null],
  ])('gives the age of the tip: %s', async (_case, genesis, age) => {
    const read = createNodeMetricsReader({
      configPath: '/c.json',
      env: {},
      readFile: withGenesis(genesis),
      fetchMetrics: async () => 'cardano_node_metrics_slotNum_int 402940',
      now: () => Date.parse('2026-12-22T15:55:59Z'),
    });
    await expect(read()).resolves.toMatchObject({ tipAgeSeconds: age });
  });

  it('gives no tip age before the node reports a slot', async () => {
    const read = createNodeMetricsReader({
      configPath: '/c.json',
      env: {},
      readFile: withGenesis({ slotLength: 1 }),
      fetchMetrics: async () => '',
    });
    await expect(read()).resolves.toMatchObject({ tipAgeSeconds: null });
  });

  it('reads the configuration files once', async () => {
    const readFile = jest.fn(config);
    const read = createNodeMetricsReader({
      configPath: '/c.json',
      env: {},
      readFile,
      fetchMetrics: jest.fn().mockResolvedValue(''),
    });
    await read();
    await read();
    expect(readFile).toHaveBeenCalledTimes(3);
  });

  it('reports a build without a metrics port as not configured', async () => {
    const fetchMetrics = jest.fn();
    const read = createNodeMetricsReader({
      configPath: '/c.json',
      env: {},
      readFile: files({ '/c.json': launcherConfig({}) }),
      fetchMetrics,
    });
    await expect(read()).resolves.toEqual({
      status: 'unavailable',
      reason: 'not-configured',
    });
    expect(fetchMetrics).not.toHaveBeenCalled();
  });

  it('reports a node that does not answer as unreachable', async () => {
    const read = createNodeMetricsReader({
      configPath: '/c.json',
      env: {},
      readFile: config,
      fetchMetrics: jest.fn().mockRejectedValue(new Error('ECONNREFUSED')),
    });
    await expect(read()).resolves.toEqual({
      status: 'unavailable',
      reason: 'unreachable',
    });
  });
});
