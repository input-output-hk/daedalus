import http from 'http';
import path from 'path';
import { readFileSync } from 'fs';
import { NODE_METRIC_NAMES } from '../../common/types/node-metrics.types';
import type {
  NodeMetricName,
  NodeMetricValues,
  NodeMetricsReading,
} from '../../common/types/node-metrics.types';

const METRIC_PREFIX = 'cardano_node_metrics_';
// The PrometheusSimple backend's suffix for each metric type.
const TYPE_SUFFIX = /_(int|real|counter)$/u;
const WANTED: ReadonlySet<string> = new Set(NODE_METRIC_NAMES);
// The node serves its metrics on loopback only, as the launcher configures it.
const METRICS_HOST = '127.0.0.1';
// The watchdog reads the same endpoint with the same cap.
export const MAX_METRICS_BYTES = 4 * 1024 * 1024;
export const METRICS_TIMEOUT_MS = 2000;

type ReadFile = (filePath: string) => string;
const readUtf8: ReadFile = (filePath) => readFileSync(filePath, 'utf8');

const isRecord = (value: unknown): value is Record<string, unknown> =>
  value !== null && typeof value === 'object' && !Array.isArray(value);

// The metrics the pulse reads from a Prometheus text exposition. Labelled
// series, comments, other metrics and values that are not finite numbers are
// skipped.
export const parseNodeMetrics = (body: string): NodeMetricValues => {
  const values: NodeMetricValues = {};
  for (const line of body.split('\n')) {
    const [name, value] = line.trim().split(/\s+/u);
    const short =
      name && value !== undefined && name.startsWith(METRIC_PREFIX)
        ? name.slice(METRIC_PREFIX.length).replace(TYPE_SUFFIX, '')
        : null;
    if (short && WANTED.has(short)) {
      const number = Number(value);
      if (Number.isFinite(number)) values[short as NodeMetricName] = number;
    }
  }
  return values;
};

// `${NAME}` placeholders expand from the environment, as the watchdog expands
// them in the same file before it reads it. An unset name expands to nothing.
export const expandPlaceholders = (
  text: string,
  env: Record<string, string | undefined>
): string =>
  text.replace(
    /\$\{([^}]*)\}/gu,
    (_placeholder, name: string) => env[name] ?? ''
  );

export type NodeMetricsSettings = {
  port: number | null;
  nodeConfigPath: string | null;
};

const NO_SETTINGS: NodeMetricsSettings = { port: null, nodeConfigPath: null };

// The node's metrics port and configuration file, from the launcher
// configuration the watchdog started this process with
// (`DAEDALUS_CONFIG_FILE`): `node.metrics_port`, and the `--config` argument
// the watchdog starts the node with.
export const readNodeMetricsSettings = (
  configPath: string | undefined,
  env: Record<string, string | undefined>,
  readFile: ReadFile = readUtf8
): NodeMetricsSettings => {
  try {
    if (!configPath || !path.isAbsolute(configPath)) return NO_SETTINGS;
    const config: unknown = JSON.parse(readFile(configPath));
    const node = isRecord(config) ? config.node : undefined;
    if (!isRecord(node)) return NO_SETTINGS;
    const { metrics_port: metricsPort, args } = node;
    const port =
      typeof metricsPort === 'number' &&
      Number.isInteger(metricsPort) &&
      metricsPort > 0 &&
      metricsPort < 65536
        ? metricsPort
        : null;
    const configIndex = Array.isArray(args) ? args.indexOf('--config') : -1;
    const configArgument =
      configIndex >= 0 ? (args as Array<unknown>)[configIndex + 1] : null;
    const nodeConfigPath =
      typeof configArgument === 'string'
        ? expandPlaceholders(configArgument, env)
        : null;
    return {
      port,
      nodeConfigPath:
        nodeConfigPath && path.isAbsolute(nodeConfigPath)
          ? nodeConfigPath
          : null,
    };
  } catch {
    return NO_SETTINGS;
  }
};

// The `ShelleyGenesisFile` the node configuration names, which a relative
// path resolves against the configuration's directory, as cardano-node
// resolves it. Null when any step fails.
type Genesis = Record<string, unknown>;

const readShelleyGenesis = (
  nodeConfigPath: string | null,
  readFile: ReadFile
): Genesis | null => {
  try {
    if (!nodeConfigPath) return null;
    const nodeConfig: unknown = JSON.parse(readFile(nodeConfigPath));
    const genesisFile = isRecord(nodeConfig)
      ? nodeConfig.ShelleyGenesisFile
      : undefined;
    if (typeof genesisFile !== 'string' || genesisFile === '') return null;
    const genesis: unknown = JSON.parse(
      readFile(path.resolve(path.dirname(nodeConfigPath), genesisFile))
    );
    return isRecord(genesis) ? genesis : null;
  } catch {
    return null;
  }
};

// The largest block body the network's Shelley genesis allows, in bytes:
// its `protocolParams.maxBlockBodySize`. A protocol parameter update can
// change the limit after genesis.
const maxBlockBodySizeOf = (genesis: Genesis | null): number | null => {
  const params = genesis?.protocolParams;
  const size = isRecord(params) ? params.maxBlockBodySize : undefined;
  return typeof size === 'number' && Number.isInteger(size) && size > 0
    ? size
    : null;
};

export const readMaxBlockBodySize = (
  nodeConfigPath: string | null,
  readFile: ReadFile = readUtf8
): number | null =>
  maxBlockBodySizeOf(readShelleyGenesis(nodeConfigPath, readFile));

type SlotClock = { startsAt: number; slotLengthMs: number };

// When slot 0 began, in milliseconds since the Unix epoch, and how long a slot
// lasts, from the Shelley genesis. It holds for a network whose slots have
// had that length from its start, as those of the experimental networks do.
const slotClockOf = (genesis: Genesis | null): SlotClock | null => {
  const startsAt =
    typeof genesis?.systemStart === 'string'
      ? Date.parse(genesis.systemStart)
      : NaN;
  const slotLength = genesis?.slotLength;
  return Number.isFinite(startsAt) &&
    typeof slotLength === 'number' &&
    Number.isFinite(slotLength) &&
    slotLength > 0
    ? { startsAt, slotLengthMs: slotLength * 1000 }
    : null;
};

const tipAgeSeconds = (
  clock: SlotClock | null,
  slotNum: number | undefined,
  takenAt: number
): number | null =>
  clock && slotNum !== undefined
    ? (takenAt - clock.startsAt - slotNum * clock.slotLengthMs) / 1000
    : null;

// One read of the node's metrics endpoint on loopback. Rejects on any status
// but 200, on a body over `maxBytes`, and after `timeoutMs`.
export const fetchNodeMetrics = (
  port: number,
  {
    timeoutMs = METRICS_TIMEOUT_MS,
    maxBytes = MAX_METRICS_BYTES,
  }: { timeoutMs?: number; maxBytes?: number } = {}
): Promise<string> =>
  new Promise((resolve, reject) => {
    let settled = false;
    const settle = (error: Error | null, body?: string) => {
      if (settled) return;
      settled = true;
      clearTimeout(timer);
      if (error) {
        request.destroy();
        reject(error);
      } else {
        resolve(body ?? '');
      }
    };
    const request = http.get(
      {
        host: METRICS_HOST,
        port,
        path: '/metrics',
        headers: { Accept: 'text/plain' },
      },
      (response) => {
        if (response.statusCode !== 200) {
          settle(new Error(`status ${response.statusCode}`));
          return;
        }
        const chunks: Array<Buffer> = [];
        let size = 0;
        response.on('data', (chunk: Buffer) => {
          size += chunk.length;
          if (size > maxBytes) settle(new Error('too large'));
          else chunks.push(chunk);
        });
        response.on('end', () =>
          settle(null, Buffer.concat(chunks).toString('utf8'))
        );
        response.on('error', (error) => settle(error));
      }
    );
    const timer = setTimeout(() => settle(new Error('timed out')), timeoutMs);
    request.on('error', (error) => settle(error));
  });

// A reader for the node metrics channel. The launcher configuration and the
// genesis are read on the first request and kept, since neither changes
// while the process runs.
export const createNodeMetricsReader = ({
  configPath,
  env,
  readFile = readUtf8,
  fetchMetrics = (port: number) => fetchNodeMetrics(port),
  now = Date.now,
}: {
  configPath: string | undefined;
  env: Record<string, string | undefined>;
  readFile?: ReadFile;
  fetchMetrics?: (port: number) => Promise<string>;
  now?: () => number;
}): (() => Promise<NodeMetricsReading>) => {
  let settings: NodeMetricsSettings | undefined;
  let genesis: Genesis | null | undefined;
  return async () => {
    if (settings === undefined)
      settings = readNodeMetricsSettings(configPath, env, readFile);
    if (settings.port == null)
      return { status: 'unavailable', reason: 'not-configured' };
    if (genesis === undefined)
      genesis = readShelleyGenesis(settings.nodeConfigPath, readFile);
    try {
      const body = await fetchMetrics(settings.port);
      const takenAt = now();
      const metrics = parseNodeMetrics(body);
      return {
        status: 'ok',
        takenAt,
        metrics,
        maxBlockBodySize: maxBlockBodySizeOf(genesis),
        tipAgeSeconds: tipAgeSeconds(
          slotClockOf(genesis),
          metrics.slotNum,
          takenAt
        ),
      };
    } catch {
      return { status: 'unavailable', reason: 'unreachable' };
    }
  };
};
