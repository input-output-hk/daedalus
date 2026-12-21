import React from 'react';
import { render, cleanup, screen } from '@testing-library/react';
import '@testing-library/jest-dom';
import { TestDecorator } from '../../../../../tests/_utils/TestDecorator';
import NetworkPulse from './NetworkPulse';

const NOW = 1_800_000_000_000;

type PulseProps = React.ComponentProps<typeof NetworkPulse>;

const pulse = (props: Partial<PulseProps> = {}) =>
  render(
    <TestDecorator>
      <NetworkPulse
        networkName="Musashi"
        status="reading"
        pollSeconds={2}
        windowMs={300000}
        minThroughputSeconds={30}
        latestReadingAt={NOW}
        throughput={{
          transactionsPerSecond: 0.2417,
          bytesPerSecond: 1540,
          seconds: 250,
        }}
        praos={{
          maxBlockBodySize: 90112,
          blockIntervalSeconds: 20,
          bytesPerSecond: 4505.6,
        }}
        maxBlockBodySize={90112}
        blockBodyLimitSource="genesis"
        blocks={[
          { at: NOW - 40000, blockNum: 12490, bytes: 12000 },
          { at: NOW - 2000, blockNum: 12491, bytes: 26302 },
        ]}
        endorsements={[{ from: NOW - 6000, to: NOW - 4000, bytes: 240400 }]}
        hasThroughputMetrics
        hasBlockMetrics
        hasLeiosMetrics
        isCatchingUp={false}
        propagation={{
          withinOneSecond: 0.9213,
          withinThreeSeconds: 0.9981,
          withinFiveSeconds: 0.9991,
          latestDelaySeconds: 0.693,
        }}
        {...props}
      />
    </TestDecorator>
  ).container;

const strip = (container: HTMLElement) =>
  container.querySelector('svg[viewBox="0 0 720 168"]');

describe('NetworkPulse', () => {
  afterEach(cleanup);

  it('names the network in its heading', () => {
    pulse();
    expect(
      screen.getByRole('heading', { name: 'Musashi network pulse' })
    ).toBeInTheDocument();
  });

  it('shows throughput beside what Praos alone could carry, with what each figure measures', () => {
    const container = pulse();
    expect(container).toHaveTextContent('0.24transactions per second');
    expect(container).toHaveTextContent('1.5kB of transactions per second');
    expect(container).toHaveTextContent('4.5kB per second at most under Praos');
    expect(container).toHaveTextContent(
      'Over the last 4 min 10 s, from the transactions in the blocks this node added to its chain'
    );
    expect(container).toHaveTextContent(
      'one block body of at most 90.1 kB every 20 s on average'
    );
  });

  it('draws each block as a stroke with the block body limit as a dashed line', () => {
    const container = pulse();
    const timeline = strip(container);
    expect(timeline?.querySelectorAll('path')).toHaveLength(2);
    expect(timeline?.querySelectorAll('rect')).toHaveLength(1);
    expect(container).toHaveTextContent('Latest block 12,491, 26.3 kB.');
    expect(container).toHaveTextContent(
      "The dashed line is the largest block body this network's genesis allows, 90.1 kB."
    );
    expect(container).toHaveTextContent(
      'fetched endorser block data it needed, 240.4 kB in this window'
    );
  });

  it('names the limit as current when the wallet supplied it', () => {
    const container = pulse({ blockBodyLimitSource: 'wallet' });
    expect(container).toHaveTextContent(
      'The dashed line is the largest block body this network currently allows, 90.1 kB.'
    );
    expect(container).toHaveTextContent(
      'The limit is the one this network currently allows;'
    );
    expect(container).not.toHaveTextContent("this network's genesis");
    expect(container).not.toHaveTextContent('!!!');
  });

  it('names the limit as the genesis limit when the genesis supplied it', () => {
    const container = pulse({ blockBodyLimitSource: 'genesis' });
    expect(container).toHaveTextContent(
      "The limit is the one in this network's genesis;"
    );
    expect(container).not.toHaveTextContent('currently allows');
    expect(container).not.toHaveTextContent('!!!');
  });

  it('hides the Praos comparison and the washes when their inputs are missing', () => {
    const container = pulse({
      praos: null,
      maxBlockBodySize: null,
      endorsements: [],
      hasLeiosMetrics: false,
    });
    expect(container).not.toHaveTextContent('under Praos');
    expect(container).not.toHaveTextContent('dashed line');
    expect(container).not.toHaveTextContent('endorser block data');
    expect(strip(container)?.querySelectorAll('rect')).toHaveLength(0);
  });

  it('leaves out throughput when the node reports no cumulative counters', () => {
    const container = pulse({ throughput: null, hasThroughputMetrics: false });
    expect(
      screen.queryByRole('heading', { name: 'Throughput' })
    ).not.toBeInTheDocument();
    expect(container).not.toHaveTextContent('Throughput shows once');
    expect(container).not.toHaveTextContent('under Praos');
    expect(screen.getByRole('heading', { name: 'Blocks' })).toBeInTheDocument();
  });

  it('leaves out the blocks when the node reports no block number', () => {
    const container = pulse({
      blocks: [],
      endorsements: [],
      hasBlockMetrics: false,
    });
    expect(
      screen.queryByRole('heading', { name: 'Blocks' })
    ).not.toBeInTheDocument();
    expect(strip(container)).toBeNull();
    expect(container).not.toHaveTextContent('No block in this window yet.');
    expect(
      screen.getByRole('heading', { name: 'Throughput' })
    ).toBeInTheDocument();
  });

  it('shows how quickly recent blocks reached the node', () => {
    const container = pulse();
    expect(container).toHaveTextContent('within 1 s92.1 %');
    expect(container).toHaveTextContent('within 3 s99.8 %');
    expect(container).toHaveTextContent('within 5 s99.9 %');
    expect(container).toHaveTextContent(
      'The share of up to the last 1,080 blocks this node fetched'
    );
    expect(container).toHaveTextContent(
      'The latest block arrived 0.69 s after its slot began.'
    );
  });

  it('says when the node has not yet fetched enough blocks for the shares', () => {
    const container = pulse({
      propagation: {
        withinOneSecond: null,
        withinThreeSeconds: null,
        withinFiveSeconds: null,
        latestDelaySeconds: 1.2,
      },
    });
    expect(container).toHaveTextContent(
      'The node reports these shares once it has fetched 45 blocks.'
    );
  });

  it('hides block propagation when the node reports none of it', () => {
    const container = pulse({ propagation: null });
    expect(container).not.toHaveTextContent('How fast blocks reach this node');
  });

  it('says when throughput will show', () => {
    expect(pulse({ throughput: null })).toHaveTextContent(
      'Throughput shows once the readings cover 30 s.'
    );
  });

  it('explains a build without a metrics port and shows nothing else', () => {
    const container = pulse({
      status: 'not-configured',
      latestReadingAt: null,
    });
    expect(screen.getByRole('status')).toHaveTextContent(
      'This build does not say where the node serves its metrics'
    );
    expect(container).not.toHaveTextContent('Throughput');
  });

  it('says when the node does not answer and keeps the last readings', () => {
    const container = pulse({ status: 'unreachable' });
    expect(screen.getByRole('status')).toHaveTextContent(
      'The node is not answering on its metrics port.'
    );
    expect(container).toHaveTextContent('Throughput');
  });

  it('says when the node is catching up', () => {
    pulse({ isCatchingUp: true });
    expect(screen.getByRole('status')).toHaveTextContent(
      'The node is catching up with the chain.'
    );
  });
});
