import { MainIpcChannel } from './lib/MainIpcChannel';
import { NODE_METRICS_CHANNEL } from '../../common/ipc/api';
import type {
  NodeMetricsRendererRequest,
  NodeMetricsMainResponse,
} from '../../common/ipc/api';
import { createNodeMetricsReader } from '../utils/nodeMetrics';
import { createNodeMetricsSampler } from '../utils/nodeMetricsSampler';
import { isDojo } from '../config';

// A Dojo build's network pulse reads the local node's metrics through the
// main process: the renderer's content security policy allows it no
// connection to the node's metrics port.
export const nodeMetricsChannel: MainIpcChannel<
  NodeMetricsRendererRequest,
  NodeMetricsMainResponse
> = new MainIpcChannel(NODE_METRICS_CHANNEL);

let sampler: ReturnType<typeof createNodeMetricsSampler> | null = null;

export const stopNodeMetricsSampling = () => sampler?.stop();

const requestedAfter = (request: unknown): number | null => {
  const after = (request as NodeMetricsRendererRequest | null)?.after;
  return typeof after === 'number' && Number.isFinite(after) ? after : null;
};

export const handleNodeMetricsRequests = () => {
  // The network pulse exists in a Dojo build alone.
  if (!isDojo) return;
  stopNodeMetricsSampling();
  const readings = createNodeMetricsSampler(
    createNodeMetricsReader({
      configPath: process.env.DAEDALUS_CONFIG_FILE,
      env: process.env,
    })
  );
  sampler = readings;
  readings.start();
  nodeMetricsChannel.onRequest((request) =>
    Promise.resolve(readings.readingsAfter(requestedAfter(request)))
  );
};
