import React from 'react';
import {
  render,
  cleanup,
  fireEvent,
  screen,
  waitFor,
} from '@testing-library/react';
import '@testing-library/jest-dom';
import { TestDecorator } from '../../../../../tests/_utils/TestDecorator';
import NetworkPulse from './NetworkPulse';
import {
  BUSY_READING_END,
  busyPulse,
  firstMinutePulse,
  pulseReadingProps,
  quietPulse,
  withPropagation,
} from '../../utils/__fixtures__/networkPulseSamples';
import type { PulseFixture } from '../../utils/__fixtures__/networkPulseSamples';

jest.mock(
  '../../assets/images/themes/dojo/wash-pooling.png',
  () => 'wash-pooling.png'
);
jest.mock(
  '../../assets/images/themes/dojo/wash-granulation.png',
  () => 'wash-granulation.png'
);

type PulseProps = Omit<React.ComponentProps<typeof NetworkPulse>, 'intl'>;

const pulse = (
  fixture: PulseFixture = busyPulse(),
  props: Partial<PulseProps> = {}
) =>
  render(
    <TestDecorator>
      <NetworkPulse
        networkName="Musashi"
        status="reading"
        {...pulseReadingProps(fixture)}
        {...props}
      />
    </TestDecorator>
  ).container;

const row = (name: string | RegExp) => screen.getByRole('img', { name });

describe('NetworkPulse', () => {
  beforeEach(() => {
    jest.spyOn(Date, 'now').mockReturnValue(BUSY_READING_END);
  });
  afterEach(() => {
    cleanup();
    jest.restoreAllMocks();
  });

  it('names the network in its heading', () => {
    pulse();
    expect(
      screen.getByRole('heading', { name: 'Musashi network pulse' })
    ).toBeInTheDocument();
  });

  it('shows the epoch, the slot, how long the node has run and the latest block on the seal', () => {
    const container = pulse();
    expect(container).toHaveTextContent('Epoch15');
    expect(container).toHaveTextContent('Slot in epoch10,850');
    expect(container).toHaveTextContent('Node running2 h 14 min');
    expect(row('Latest block 15,714')).toHaveTextContent('15,714');
    expect(container).toHaveTextContent('Latest block, 13 s ago');
  });

  it('shows throughput with its units inline, spelled out for screen readers', () => {
    const container = pulse();
    expect(container).toHaveTextContent('53.1 TPS');
    expect(container).toHaveTextContent('70.8 kB/s');
    expect(container).toHaveTextContent('53.1 transactions per second');
    expect(container).toHaveTextContent('70.8 kB per second');
    expect(container).toHaveTextContent('15.7 × Praos');
    expect(container).toHaveTextContent('Praos at most 4.5 kB/s');
    expect(
      row(
        'Measured 70.8 kB per second against at most 4.5 kB per second under Praos alone'
      )
    ).toBeInTheDocument();
    expect(container).toHaveTextContent('1,387,449 transactions, 1.83 GB');
    expect(container).toHaveTextContent('Mempool3,522 transactions');
  });

  it('says when the network carried no transactions and when the last one was', () => {
    const container = pulse(quietPulse(BUSY_READING_END));
    expect(container).toHaveTextContent('No transactions in the last 5 min');
    expect(container).toHaveTextContent('Last one 12 min ago');
  });

  it('measures throughput once the readings cover 30 s', () => {
    const container = pulse(firstMinutePulse(BUSY_READING_END));
    expect(container).toHaveTextContent('Last 24 s');
    expect(container).toHaveTextContent('Measuring');
    expect(container).toHaveTextContent('24 of 30 s of readings');
    expect(
      row('Not measured yet. Praos alone carries at most 4.5 kB per second')
    ).toBeInTheDocument();
  });

  it('describes each propagation row, and the 5 s row against the 95 % line', () => {
    const container = pulse();
    expect(row('Within 1 s: 93.2 % of blocks')).toBeInTheDocument();
    expect(row('Within 3 s: 99.2 % of blocks')).toBeInTheDocument();
    expect(
      row('Within 5 s: 100.0 % of blocks, at or above the 95 % line')
    ).toBeInTheDocument();
    expect(container).toHaveTextContent('0.55 slatest block');
    expect(container).toHaveTextContent('Up to 1,080 blocks');
  });

  it('marks the 5 s share below the line in ochre and under 90 % in vermilion', () => {
    pulse(withPropagation(busyPulse(), 'below'));
    expect(
      row(
        'Within 5 s: 93.2 % of blocks, below the 95 % line. 6.8 % of blocks took 5 s or more to reach this node.'
      )
    ).toBeInTheDocument();
    expect(screen.getByText('93.2 %')).toHaveClass('levelBelow');
    cleanup();
    const container = pulse(withPropagation(busyPulse(), 'well'));
    expect(
      row(/^Within 5 s: .* % of blocks, well below the 95 % line\./)
    ).toBeInTheDocument();
    expect(container.querySelector('.levelWell')).not.toBeNull();
    expect(container).toHaveTextContent(
      'Latest block, 6.84 s after its slot began, more than 5 s'
    );
  });

  it('says when the shares will be ready', () => {
    const container = pulse(firstMinutePulse(BUSY_READING_END));
    expect(row('Within 5 s: not reported yet')).toBeInTheDocument();
    expect(container).toHaveTextContent(
      'Ready after the node fetches 45 blocks'
    );
  });

  it('summarises the blocks timeline for screen readers', () => {
    pulse();
    expect(
      row(
        'Blocks timeline, last 5 minutes. 16 ranking blocks: 7 with transactions of their own, 9 certifying an endorser block. 9 endorser blocks certified, 15,478 transactions and 20.6 MB applied with them. Use the left and right arrow keys to step through the blocks.'
      )
    ).toBeInTheDocument();
  });

  it('labels the registers and their legends briefly', () => {
    const container = pulse();
    expect(container).toHaveTextContent(
      'Ranking blockswith transactionsemptyEndorser blockscertifiedlargest 2.59 MB'
    );
    expect(container).toHaveTextContent('16 blocks, one every 19 s');
    expect(container).toHaveTextContent('90.1 kB limit');
  });

  it('shows the endorser blocks held and the latest block in the footer', () => {
    const container = pulse();
    expect(container).toHaveTextContent(
      'Endorser blocks held105 volatile, 3,296 immutable'
    );
    expect(container).toHaveTextContent(
      'Latest block, ranking block974 bytes, certified an endorser block'
    );
  });

  it('gives blocks that arrived in one reading no kind of their own', () => {
    const container = pulse(busyPulse({ together: true }));
    expect(container).toHaveTextContent('15,7062 min agonot reportednot known');
    expect(
      row(/16 ranking blocks: .*, 2 arriving with another block\./)
    ).toBeInTheDocument();
  });

  it('marks where the readings start while they cover less than the window', () => {
    const container = pulse(firstMinutePulse(BUSY_READING_END));
    expect(container).toHaveTextContent('Readings start');
    expect(container).toHaveTextContent('1 since readings began 24 s ago');
    expect(container).toHaveTextContent(
      'No endorser blocks certified since readings began'
    );
  });

  it('steps through the blocks with the arrow keys and describes each in a tooltip', async () => {
    pulse();
    const plot = row(/^Blocks timeline/);
    plot.focus();
    fireEvent.keyDown(plot, { key: 'ArrowLeft' });
    await waitFor(() =>
      expect(screen.getByText('Block 15,714')).toBeInTheDocument()
    );
    expect(plot).toHaveAttribute('aria-describedby');
    fireEvent.keyDown(plot, { key: 'Escape' });
    await waitFor(() => expect(plot).not.toHaveAttribute('aria-describedby'));
  });

  it('opens an info popover on click and closes it with Escape', async () => {
    pulse();
    const button = screen.getByRole('button', { name: 'About throughput' });
    fireEvent.click(button);
    await waitFor(() =>
      expect(
        screen.getByRole('dialog', { name: 'About throughput' })
      ).toBeInTheDocument()
    );
    expect(button).toHaveAttribute('aria-expanded', 'true');
    fireEvent.keyDown(document, { key: 'Escape' });
    await waitFor(() =>
      expect(button).toHaveAttribute('aria-expanded', 'false')
    );
    expect(button).toHaveFocus();
  });

  it('leaves out throughput when the node reports no cumulative counters', () => {
    pulse(busyPulse(), { throughput: null, hasThroughputMetrics: false });
    expect(
      screen.queryByRole('heading', { name: 'Throughput' })
    ).not.toBeInTheDocument();
    expect(
      screen.getByRole('heading', { name: 'Propagation' })
    ).toBeInTheDocument();
  });

  it('leaves out the blocks when the node reports no block number', () => {
    pulse(busyPulse(), { hasBlockMetrics: false });
    expect(
      screen.queryByRole('heading', { name: 'Blocks' })
    ).not.toBeInTheDocument();
    expect(
      screen.getByRole('heading', { name: 'Throughput' })
    ).toBeInTheDocument();
  });

  it('leaves out propagation when the node reports none of it', () => {
    pulse(busyPulse(), { propagation: null });
    expect(
      screen.queryByRole('heading', { name: 'Propagation' })
    ).not.toBeInTheDocument();
  });

  it('explains a build without a metrics port and shows nothing else', () => {
    const container = pulse(busyPulse(), {
      status: 'not-configured',
      latestReadingAt: null,
    });
    expect(screen.getByRole('status')).toHaveTextContent(
      'This build does not say where the node serves its metrics'
    );
    expect(container).not.toHaveTextContent('Throughput');
  });

  it('says when the node does not answer and keeps the last readings', () => {
    const container = pulse(busyPulse(), { status: 'unreachable' });
    expect(screen.getByRole('status')).toHaveTextContent(
      'The node is not answering on its metrics port.'
    );
    expect(container).toHaveTextContent('Throughput');
  });

  it('says while it waits for the first reading', () => {
    pulse(busyPulse(), { latestReadingAt: null });
    expect(screen.getByRole('status')).toHaveTextContent(
      "Reading the node's metrics."
    );
  });

  it('says when the node is catching up', () => {
    pulse(busyPulse(), { isCatchingUp: true });
    expect(screen.getByRole('status')).toHaveTextContent(
      'The node is catching up with the chain.'
    );
  });
});
