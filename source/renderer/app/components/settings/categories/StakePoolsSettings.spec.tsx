import React from 'react';
import { render, cleanup } from '@testing-library/react';
import '@testing-library/jest-dom';
import { TestDecorator } from '../../../../../../tests/_utils/TestDecorator';
import StakePoolsSettings from './StakePoolsSettings';
import { SMASH_SERVERS_LIST } from '../../../config/stakingConfig';

const renderSettings = (smashServerUrl: string) =>
  render(
    <TestDecorator>
      <StakePoolsSettings
        smashServerUrl={smashServerUrl}
        onSelectSmashServerUrl={jest.fn()}
        onResetSmashServerError={jest.fn()}
        isLoading={false}
        onOpenExternalLink={jest.fn()}
        isSyncing={false}
        syncPercentage={100}
      />
    </TestDecorator>
  );

const listedOptions = (container: HTMLElement) =>
  Array.from(container.querySelectorAll('li.option')).map(
    (option) => option.textContent
  );

describe('StakePoolsSettings', () => {
  const originalUrl = SMASH_SERVERS_LIST.iohk.url;

  afterEach(() => {
    cleanup();
    delete (global as any).isDojo;
    SMASH_SERVERS_LIST.iohk.url = originalUrl;
  });

  it('offers the IOHK server where the network has one', () => {
    SMASH_SERVERS_LIST.iohk.url = 'https://smash.example.org';
    const { container } = renderSettings('https://smash.example.org');
    const options = listedOptions(container);
    expect(options).toHaveLength(3);
    expect(options.some((text) => /IOHK/.test(text))).toBe(true);
  });

  it('offers the IOHK server in a build that is not Dojo, without a URL', () => {
    SMASH_SERVERS_LIST.iohk.url = undefined;
    const { container } = renderSettings('direct');
    const options = listedOptions(container);
    expect(options).toHaveLength(3);
    expect(options.some((text) => /IOHK/.test(text))).toBe(true);
  });

  it('does not offer the IOHK server in a Dojo build without a URL', () => {
    (global as any).isDojo = true;
    SMASH_SERVERS_LIST.iohk.url = undefined;
    const { container } = renderSettings('direct');
    const options = listedOptions(container);
    expect(options).toHaveLength(2);
    expect(options.some((text) => /IOHK/.test(text))).toBe(false);
  });
});
