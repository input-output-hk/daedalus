// The node metrics a Dojo build's network pulse reads, by the name the node
// gives each metric between the `cardano_node_metrics_` prefix and the type
// suffix (`_int`, `_real` or `_counter`) that the PrometheusSimple backend
// adds. A metric the node does not serve is absent from a reading.
export const NODE_METRIC_NAMES = [
  // Transactions, and their bytes, applied by the blocks pushed to the
  // ledger since the node started. An endorsed endorser block's
  // transactions count with the ranking block that certifies it.
  'cumulativeTxs',
  'cumulativeTxBytes',
  // The block number and slot of the node's tip, and the tip's epoch and
  // slot within that epoch.
  'blockNum',
  'slotNum',
  'epoch',
  'slotInEpoch',
  // The size in bytes of the latest block the node fetched, and the seconds
  // from the start of its slot until the fetch completed.
  'blockfetchclient_blocksize',
  'blockfetchclient_blockdelay',
  // The share of the node's recently fetched blocks that arrived within 1,
  // 3 and 5 seconds of the start of their slot.
  'blockfetchclient_blockdelay_cdfOne',
  'blockfetchclient_blockdelay_cdfThree',
  'blockfetchclient_blockdelay_cdfFive',
  // Bytes of endorser block bodies, and of the transactions they list, that
  // the node fetched because it needed them.
  'leiosFetchBodyGoodBytes',
  'leiosFetchTxsGoodBytes',
  // Endorser blocks the node holds in its volatile and immutable stores.
  'leiosDbVolatileEbs',
  'leiosDbImmutableEbs',
  // Transactions waiting in the node's mempool.
  'txsInMempool',
  // When the node process started, in seconds since the Unix epoch.
  'node_start_time',
] as const;

export type NodeMetricName = (typeof NODE_METRIC_NAMES)[number];

export type NodeMetricValues = Partial<Record<NodeMetricName, number>>;

export type NodeMetricsReading =
  | {
      status: 'ok';
      // When the main process received the reading, in milliseconds since
      // the Unix epoch.
      takenAt: number;
      metrics: NodeMetricValues;
      // The largest block body the node's Shelley genesis allows, in bytes,
      // or null when it could not be read.
      maxBlockBodySize: number | null;
      // How long before `takenAt` the slot of the node's tip began, in
      // seconds, or null when the tip or the genesis could not be read.
      tipAgeSeconds: number | null;
    }
  | {
      status: 'unavailable';
      // `not-configured`: the build names no metrics port. `unreachable`: the
      // node did not answer, or answered with something other than metrics.
      reason: 'not-configured' | 'unreachable';
    };
