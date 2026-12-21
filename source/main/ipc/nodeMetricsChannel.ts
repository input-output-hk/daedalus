import { MainIpcChannel } from './lib/MainIpcChannel';
import { NODE_METRICS_CHANNEL } from '../../common/ipc/api';
import type {
  NodeMetricsRendererRequest,
  NodeMetricsMainResponse,
} from '../../common/ipc/api';
import { createNodeMetricsReader } from '../utils/nodeMetrics';

// A Dojo build's network pulse reads the local node's metrics through the
// main process: the renderer's content security policy allows it no
// connection to the node's metrics port.
export const nodeMetricsChannel: MainIpcChannel<
  NodeMetricsRendererRequest,
  NodeMetricsMainResponse
> = new MainIpcChannel(NODE_METRICS_CHANNEL);

export const handleNodeMetricsRequests = () => {
  const readNodeMetrics = createNodeMetricsReader({
    configPath: process.env.DAEDALUS_CONFIG_FILE,
    env: process.env,
  });
  nodeMetricsChannel.onRequest(() => readNodeMetrics());
};
