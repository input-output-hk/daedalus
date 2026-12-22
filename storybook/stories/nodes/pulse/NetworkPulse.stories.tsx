import React from 'react';
import { storiesOf } from '@storybook/react';
import StoryDecorator from '../../_support/StoryDecorator';
import NetworkPulse from '../../../../source/renderer/app/components/network-pulse/NetworkPulse';
import {
  busyPulse,
  firstMinutePulse,
  pulseReadingProps,
  quietPulse,
  withEmptyBlock,
  withPropagation,
} from '../../../../source/renderer/app/utils/__fixtures__/networkPulseSamples';
import { THEMES } from '../../../../source/renderer/app/themes';
import type { PulseFixture } from '../../../../source/renderer/app/utils/__fixtures__/networkPulseSamples';

// The readings end now, so the page's clock reads them as they were taken.
const now = Date.now();

const page = (fixture: PulseFixture, theme: string, props = {}) => (
  <NetworkPulse
    theme={theme}
    networkName="Musashi"
    status="reading"
    {...pulseReadingProps(fixture)}
    {...props}
  />
);

// Draws a story in the theme chosen in the toolbar.
const inTheme =
  (draw: (theme: string) => React.ReactElement) =>
  (_args: unknown, context: unknown) =>
    draw((context as { currentTheme: string }).currentTheme);

// Brush strokes in the Dojo themes, plain bars in every other.
storiesOf('Nodes / Network pulse', module)
  .addDecorator((story) => <StoryDecorator>{story()}</StoryDecorator>)
  .add(
    'Busy network',
    inTheme((currentTheme) => page(busyPulse({ now }), currentTheme))
  )
  .add(
    'Quiet network',
    inTheme((currentTheme) => page(quietPulse(now), currentTheme))
  )
  .add(
    'First minute',
    inTheme((currentTheme) => page(firstMinutePulse(now), currentTheme))
  )
  .add(
    'Propagation below the line',
    inTheme((currentTheme) =>
      page(withPropagation(busyPulse({ now }), 'below'), currentTheme)
    )
  )
  .add(
    'Propagation well below the line',
    inTheme((currentTheme) =>
      page(withPropagation(busyPulse({ now }), 'well'), currentTheme)
    )
  )
  .add(
    'Two blocks in one reading',
    inTheme((currentTheme) =>
      page(busyPulse({ now, together: true }), currentTheme)
    )
  )
  .add(
    'Node without throughput counters',
    inTheme((currentTheme) =>
      page(busyPulse({ now }), currentTheme, {
        throughput: null,
        hasThroughputMetrics: false,
      })
    )
  )
  .add(
    'Node without propagation metrics',
    inTheme((currentTheme) =>
      page(busyPulse({ now }), currentTheme, { propagation: null })
    )
  )
  .add(
    'Node catching up',
    inTheme((currentTheme) =>
      page(busyPulse({ now }), currentTheme, { isCatchingUp: true })
    )
  )
  .add(
    'Node not answering',
    inTheme((currentTheme) =>
      page(busyPulse({ now }), currentTheme, { status: 'unreachable' })
    )
  )
  .add(
    'Waiting for the first reading',
    inTheme((currentTheme) =>
      page(busyPulse({ now }), currentTheme, { latestReadingAt: null })
    )
  )
  .add(
    'No metrics port',
    inTheme((currentTheme) =>
      page(busyPulse({ now }), currentTheme, {
        status: 'not-configured',
        latestReadingAt: null,
      })
    )
  );

// The plain drawing, whichever theme is chosen.
const clean = (fixture: PulseFixture) => page(fixture, THEMES.LIGHT_BLUE);

storiesOf('Nodes / Network pulse, clean style', module)
  .addDecorator((story) => <StoryDecorator>{story()}</StoryDecorator>)
  .add('Every kind of block', () =>
    clean(withEmptyBlock(busyPulse({ now, together: true })))
  )
  .add('Busy network', () => clean(busyPulse({ now })))
  .add('Quiet network', () => clean(quietPulse(now)))
  .add('First minute', () => clean(firstMinutePulse(now)))
  .add('Propagation below the line', () =>
    clean(withPropagation(busyPulse({ now }), 'below'))
  )
  .add('Propagation well below the line', () =>
    clean(withPropagation(busyPulse({ now }), 'well'))
  );
