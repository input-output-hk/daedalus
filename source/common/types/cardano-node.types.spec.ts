import { NetworkMagics, NetworkNameOptions } from './cardano-node.types';

describe('NetworkMagics', () => {
  it('maps dojo to the Musashi network magic', () => {
    expect(NetworkMagics.dojo).toEqual([164, 0]);
    expect(NetworkNameOptions.dojo).toBe('dojo');
  });

  it.each([
    ['mainnet', [1, null]],
    ['preprod', [1, 0]],
    ['preview', [2, 0]],
  ])('keeps the %s magic', (network, magic) => {
    expect(NetworkMagics[network]).toEqual(magic);
  });
});
