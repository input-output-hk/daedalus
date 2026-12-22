import React from 'react';
import { Provider } from 'mobx-react';
import { observable, runInAction } from 'mobx';
import { act, render, cleanup } from '@testing-library/react';
import '@testing-library/jest-dom';
import { TestDecorator } from '../../../../../tests/_utils/TestDecorator';
import { THEMES } from '../../themes';
import {
  BUSY_READING_END,
  busyPulse,
  pulseReadingProps,
} from '../../utils/__fixtures__/networkPulseSamples';
import NetworkPulsePage from './NetworkPulsePage';

jest.mock(
  '../MainLayout',
  () =>
    ({ children }) =>
      children
);

describe('NetworkPulsePage', () => {
  beforeEach(() => {
    jest.spyOn(Date, 'now').mockReturnValue(BUSY_READING_END);
  });
  afterEach(() => {
    cleanup();
    jest.restoreAllMocks();
  });

  it('redraws the open page when the theme changes', () => {
    const profile = observable({ currentTheme: THEMES.DOJO });
    const stores = {
      profile,
      networkPulse: { status: 'reading', ...pulseReadingProps(busyPulse()) },
    };
    const { container } = render(
      <TestDecorator>
        <Provider stores={stores} actions={{}}>
          <NetworkPulsePage />
        </Provider>
      </TestDecorator>
    );
    expect(container.querySelector('feImage')).not.toBeNull();
    act(() =>
      runInAction(() => {
        profile.currentTheme = THEMES.LIGHT_BLUE;
      })
    );
    expect(container.querySelector('feImage')).toBeNull();
    expect(container).toHaveTextContent('16 blocks, one every 19 s');
  });
});
