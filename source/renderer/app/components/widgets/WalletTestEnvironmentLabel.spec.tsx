import React from 'react';
import { render, cleanup } from '@testing-library/react';
import '@testing-library/jest-dom';
import { TestDecorator } from '../../../../../tests/_utils/TestDecorator';
import WalletTestEnvironmentLabel from './WalletTestEnvironmentLabel';

const renderLabel = (network: string) =>
  render(
    <TestDecorator>
      <WalletTestEnvironmentLabel network={network} />
    </TestDecorator>
  ).container;

describe('WalletTestEnvironmentLabel', () => {
  const originalDojoNetwork = global.dojoNetwork;
  const originalIsFlight = global.isFlight;

  afterEach(() => {
    cleanup();
    global.dojoNetwork = originalDojoNetwork;
    global.isFlight = originalIsFlight;
  });

  it('names the network, its magic and its genesis date in a Dojo build', () => {
    global.dojoNetwork = { name: 'musashi', magic: 164, respin: '20261218' };
    expect(renderLabel('dojo')).toHaveTextContent('Musashi 164 · 2026-12-18');
  });

  it('follows the entry when the network is respun', () => {
    global.dojoNetwork = { name: 'musashi', magic: 164, respin: '20270102' };
    expect(renderLabel('dojo')).toHaveTextContent('Musashi 164 · 2027-01-02');
  });

  it('follows the entry when the network changes', () => {
    global.dojoNetwork = { name: 'kitsune', magic: 7, respin: '20270301' };
    expect(renderLabel('dojo')).toHaveTextContent('Kitsune 7 · 2027-03-01');
  });

  it('shows the product name when the entry gave no network', () => {
    global.dojoNetwork = undefined;
    expect(renderLabel('dojo')).toHaveTextContent('Dojo');
  });

  it('keeps the label of another network', () => {
    global.dojoNetwork = undefined;
    expect(renderLabel('preprod')).toHaveTextContent('Pre-Prod');
  });
});
