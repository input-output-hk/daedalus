import React from 'react';
import { render, cleanup, screen } from '@testing-library/react';
import '@testing-library/jest-dom';
import { TestDecorator } from '../../../../../tests/_utils/TestDecorator';
import { CATEGORIES_BY_NAME } from '../../config/sidebarConfig';
import { THEMES } from '../../themes';
import Sidebar from './Sidebar';

// Jest gives neither an imported SVG its source nor an inline SVG a drawing,
// so each icon shows its name here.
jest.mock(
  'react-svg-inline',
  () =>
    ({ svg }) =>
      String(svg)
);
jest.mock(
  '../../assets/images/sidebar/network-pulse-ic.inline.svg',
  () => 'strokes'
);
jest.mock(
  '../../assets/images/sidebar/network-pulse-bars-ic.inline.svg',
  () => 'bars'
);

const sidebar = (currentTheme: string) => (
  <TestDecorator>
    <Sidebar
      menus={null}
      categories={[
        CATEGORIES_BY_NAME.SETTINGS,
        CATEGORIES_BY_NAME.NETWORK_PULSE,
      ]}
      activeSidebarCategory={CATEGORIES_BY_NAME.SETTINGS.route}
      isShowingSubMenus={false}
      pathname="/settings"
      network="testnet"
      onActivateCategory={jest.fn()}
      onAddWallet={jest.fn()}
      isShelleyActivated
      currentTheme={currentTheme}
    />
  </TestDecorator>
);

const icons = () => screen.getAllByRole('button').map((b) => b.innerHTML);

describe('Sidebar', () => {
  afterEach(cleanup);

  it("changes the network pulse badge's icon with the theme, and no other", () => {
    const { rerender } = render(sidebar(THEMES.DOJO));
    const [settings, brush] = icons();
    expect(brush).toContain('strokes');
    rerender(sidebar(THEMES.LIGHT_BLUE));
    const [settingsAfter, clean] = icons();
    expect(settingsAfter).toBe(settings);
    expect(clean).toContain('bars');
    rerender(sidebar(THEMES.DARK_DOJO));
    expect(icons()[1]).toBe(brush);
    rerender(sidebar(THEMES.DARK_CARDANO));
    expect(icons()[1]).toBe(clean);
  });
});
