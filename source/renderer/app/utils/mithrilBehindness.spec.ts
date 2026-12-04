import { computeBehindByEpochs } from './mithrilBehindness';

describe('computeBehindByEpochs (chunk form)', () => {
  it('counts 20 chunks per epoch on a network with no Byron era', () => {
    expect(computeBehindByEpochs(0, 9479, 'preview')).toBe(473);
  });

  it('counts each mainnet Byron chunk as a whole epoch', () => {
    // Chunks 0-207 are the 208 Byron epochs; 9479 is in epoch 671.
    expect(computeBehindByEpochs(0, 9479, 'mainnet')).toBe(671);
    expect(computeBehindByEpochs(100, 208, 'mainnet')).toBe(108);
  });

  it('counts 20 chunks per epoch once mainnet is past Byron', () => {
    expect(computeBehindByEpochs(9000, 9479, 'mainnet')).toBe(24);
  });

  it('applies the 4-epoch Byron era on preprod', () => {
    expect(computeBehindByEpochs(0, 24, 'preprod')).toBe(5);
  });

  it('never reports a negative gap', () => {
    expect(computeBehindByEpochs(500, 400, 'mainnet')).toBe(0);
  });
});
