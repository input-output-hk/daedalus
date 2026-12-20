import { getNetworkExplorerPath, getNetworkExplorerUrlByType } from './network';

describe('getNetworkExplorerUrlByType', () => {
  it.each([
    ['mainnet', 'https://explorer.cardano.org/mainnet/tx/abc'],
    ['preprod', 'https://explorer.cardano.org/preprod/tx/abc'],
    ['preview', 'https://explorer.cardano.org/preview/tx/abc'],
    ['staging', 'https://explorer.cardano.org/mainnet/tx/abc'],
    ['development', 'https://explorer.cardano.org/mainnet/tx/abc'],
    [undefined, 'https://explorer.cardano.org/mainnet/tx/abc'],
  ])('links a transaction on %s to %s', (network, expected) => {
    expect(getNetworkExplorerUrlByType('tx', 'abc', network)).toBe(expected);
  });

  it.each([
    ['tx', 'https://explorer.cardano.org/preview/tx/id1'],
    ['address', 'https://explorer.cardano.org/preview/address/id1'],
    ['drep', 'https://explorer.cardano.org/preview/drep/id1'],
  ] as const)(
    'keeps the %s link of an existing network unchanged',
    (type, expected) => {
      expect(getNetworkExplorerUrlByType(type, 'id1', 'preview')).toBe(
        expected
      );
    }
  );

  it.each([
    [
      'tx',
      '290d7ce5511867c7e2a27d8d81aa864144e48a0ef3a9f4556bb81b98b6240213',
      'https://kleioscan.com/#/musashi/tx/290d7ce5511867c7e2a27d8d81aa864144e48a0ef3a9f4556bb81b98b6240213',
    ],
    [
      'address',
      'addr_test1zpwtjwy49s0lthl9v876s6z9wv62763ddta3uwa60q8qes4g9322quwnkkp77kc5h3rqrfg0qcn2mmf2jmvkh83y205s85xj8g',
      'https://kleioscan.com/#/musashi/address/addr_test1zpwtjwy49s0lthl9v876s6z9wv62763ddta3uwa60q8qes4g9322quwnkkp77kc5h3rqrfg0qcn2mmf2jmvkh83y205s85xj8g',
    ],
    [
      'drep',
      'drep1447mys6vxgeu9ptr08z7g8s9zx7v5n4hcnswkuhq9e83cwygfph',
      'https://kleioscan.com/#/musashi/drep/drep1447mys6vxgeu9ptr08z7g8s9zx7v5n4hcnswkuhq9e83cwygfph',
    ],
  ] as const)('links a dojo %s to KleioScan', (type, id, expected) => {
    expect(getNetworkExplorerUrlByType(type, id, 'dojo')).toBe(expected);
  });

  it('does not send a dojo link to the mainnet explorer', () => {
    expect(getNetworkExplorerUrlByType('tx', 'abc', 'dojo')).not.toContain(
      'explorer.cardano.org'
    );
  });
});

describe('getNetworkExplorerPath', () => {
  it('keeps the explorer path of existing networks', () => {
    expect(getNetworkExplorerPath('preprod')).toBe('preprod');
    expect(getNetworkExplorerPath('dojo')).toBe('mainnet');
  });
});
