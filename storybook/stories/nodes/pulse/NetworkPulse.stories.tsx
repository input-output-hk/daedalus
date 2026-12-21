import React from 'react';
import type { ComponentProps } from 'react';
import { storiesOf } from '@storybook/react';
import StoryDecorator from '../../_support/StoryDecorator';
import NetworkPulse from '../../../../source/renderer/app/components/network-pulse/NetworkPulse';

const now = Date.now();

// Illustrative figures for five busy minutes on a Leios network with Musashi's
// parameters: a block about every 20 seconds, endorser block data fetched
// between them, and more transaction data than Praos alone could carry.
const blocks = Array.from({ length: 15 }, (_, index) => ({
  at: now - 290000 + index * 20000 + ((index * 7919) % 9000),
  blockNum: 12477 + index,
  bytes: 3000 + ((index * 15485863) % 60000),
}));
const endorsements = blocks.slice(1).map(({ at }, index) => ({
  from: at - 10000,
  to: at - 8000,
  bytes: 40000 + ((index * 104729) % 260000),
}));

const liveProps: Omit<ComponentProps<typeof NetworkPulse>, 'intl'> = {
  networkName: 'Musashi',
  status: 'reading',
  pollSeconds: 2,
  windowMs: 300000,
  minThroughputSeconds: 30,
  latestReadingAt: now,
  throughput: {
    transactionsPerSecond: 21.4,
    bytesPerSecond: 37200,
    seconds: 298,
  },
  praos: {
    maxBlockBodySize: 90112,
    blockIntervalSeconds: 20,
    bytesPerSecond: 4505.6,
  },
  maxBlockBodySize: 90112,
  blockBodyLimitSource: 'genesis',
  blocks,
  endorsements,
  hasThroughputMetrics: true,
  hasBlockMetrics: true,
  hasLeiosMetrics: true,
  isCatchingUp: false,
  propagation: {
    withinOneSecond: 0.9213,
    withinThreeSeconds: 0.9981,
    withinFiveSeconds: 0.9991,
    latestDelaySeconds: 0.693,
  },
};

storiesOf('Nodes / Network pulse', module)
  .addDecorator((story) => <StoryDecorator>{story()}</StoryDecorator>)
  .add('Leios network', () => <NetworkPulse {...liveProps} />)
  .add('Quiet network', () => (
    <NetworkPulse
      {...liveProps}
      throughput={{
        transactionsPerSecond: 0.24,
        bytesPerSecond: 1540,
        seconds: 250,
      }}
      blocks={blocks.slice(-4).map((block) => ({ ...block, bytes: 6200 }))}
      endorsements={[]}
    />
  ))
  .add('Node without Leios or propagation metrics', () => (
    <NetworkPulse
      {...liveProps}
      endorsements={[]}
      hasLeiosMetrics={false}
      propagation={null}
      praos={null}
      maxBlockBodySize={null}
    />
  ))
  .add('Node without throughput counters', () => (
    <NetworkPulse
      {...liveProps}
      throughput={null}
      hasThroughputMetrics={false}
    />
  ))
  .add('First readings', () => (
    <NetworkPulse
      {...liveProps}
      throughput={null}
      blocks={[]}
      endorsements={[]}
      propagation={{
        withinOneSecond: null,
        withinThreeSeconds: null,
        withinFiveSeconds: null,
        latestDelaySeconds: 1.2,
      }}
    />
  ))
  .add('Node not answering', () => (
    <NetworkPulse {...liveProps} status="unreachable" />
  ))
  .add('No metrics port', () => (
    <NetworkPulse
      {...liveProps}
      status="not-configured"
      latestReadingAt={null}
    />
  ));
