import { RendererIpcChannel } from './lib/RendererIpcChannel';
import { NODE_METRICS_CHANNEL } from '../../../common/ipc/api';
import type {
  NodeMetricsRendererRequest,
  NodeMetricsMainResponse,
} from '../../../common/ipc/api';

export const nodeMetricsChannel: RendererIpcChannel<
  NodeMetricsMainResponse,
  NodeMetricsRendererRequest
> = new RendererIpcChannel(NODE_METRICS_CHANNEL);
