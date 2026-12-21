import React from 'react';
import { storiesOf } from '@storybook/react';
import StoryDecorator from '../../_support/StoryDecorator';
import NetworkPulse from '../../../../source/renderer/app/components/network-pulse/NetworkPulse';
import {
  busyPulse,
  firstMinutePulse,
  pulseReadingProps,
  quietPulse,
  withPropagation,
} from '../../../../source/renderer/app/utils/__fixtures__/networkPulseSamples';
import type { PulseFixture } from '../../../../source/renderer/app/utils/__fixtures__/networkPulseSamples';

// The readings end now, so the page's clock reads them as they were taken.
const now = Date.now();

const page = (fixture: PulseFixture, props = {}) => (
  <NetworkPulse
    networkName="Musashi"
    status="reading"
    {...pulseReadingProps(fixture)}
    {...props}
  />
);

storiesOf('Nodes / Network pulse', module)
  .addDecorator((story) => <StoryDecorator>{story()}</StoryDecorator>)
  .add('Busy network', () => page(busyPulse({ now })))
  .add('Quiet network', () => page(quietPulse(now)))
  .add('First minute', () => page(firstMinutePulse(now)))
  .add('Propagation below the line', () =>
    page(withPropagation(busyPulse({ now }), 'below'))
  )
  .add('Propagation well below the line', () =>
    page(withPropagation(busyPulse({ now }), 'well'))
  )
  .add('Two blocks in one reading', () =>
    page(busyPulse({ now, together: true }))
  )
  .add('Node without throughput counters', () =>
    page(busyPulse({ now }), { throughput: null, hasThroughputMetrics: false })
  )
  .add('Node without propagation metrics', () =>
    page(busyPulse({ now }), { propagation: null })
  )
  .add('Node catching up', () =>
    page(busyPulse({ now }), { isCatchingUp: true })
  )
  .add('Node not answering', () =>
    page(busyPulse({ now }), { status: 'unreachable' })
  )
  .add('Waiting for the first reading', () =>
    page(busyPulse({ now }), { latestReadingAt: null })
  )
  .add('No metrics port', () =>
    page(busyPulse({ now }), {
      status: 'not-configured',
      latestReadingAt: null,
    })
  );
