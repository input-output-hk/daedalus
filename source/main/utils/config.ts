import { readFileSync } from 'fs';
import path from 'path';

const PACKAGE_CLUSTERS = [
  'mainnet',
  'mainnet-flight',
  'preprod',
  'preview',
  'dojo',
  'selfnode',
] as const;
type DappPackageCluster = (typeof PACKAGE_CLUSTERS)[number];
type DappNetworkCluster = Exclude<DappPackageCluster, 'mainnet-flight'>;

export type DappRuntimeConfig = Readonly<{
  cardanoWalletSourceRevision: string;
  cip30Enabled: boolean;
  dappBrowserPolicy: unknown;
  dappSandboxPackageCluster: DappPackageCluster;
  dappNetwork: Readonly<{
    cluster: DappNetworkCluster;
    genesisFile: string;
    genesisHash: string;
  }>;
}>;

type RawDappRuntimeConfig = Partial<{
  cardanoWalletSourceRevision: unknown;
  cip30Enabled: unknown;
  dappBrowserPolicy: unknown;
  dappSandboxPackageCluster: unknown;
  dappNetwork: unknown;
}>;

export const readDappRuntimeConfig = (
  configPath: string | undefined
): DappRuntimeConfig => {
  try {
    if (!configPath || !path.isAbsolute(configPath))
      throw new Error('invalid path');
    const parsed: unknown = JSON.parse(readFileSync(configPath, 'utf8'));
    if (parsed === null || typeof parsed !== 'object' || Array.isArray(parsed))
      throw new Error('invalid config');

    const config = parsed as RawDappRuntimeConfig;
    const packageCluster = config.dappSandboxPackageCluster;
    const network = config.dappNetwork;
    const sourceRevision = config.cardanoWalletSourceRevision;
    if (
      typeof sourceRevision !== 'string' ||
      !/^[0-9a-f]{40}$/u.test(sourceRevision) ||
      typeof packageCluster !== 'string' ||
      !PACKAGE_CLUSTERS.includes(
        packageCluster as (typeof PACKAGE_CLUSTERS)[number]
      ) ||
      network === null ||
      typeof network !== 'object' ||
      Array.isArray(network)
    )
      throw new Error('invalid identity');
    const trustedPackageCluster = packageCluster as DappPackageCluster;
    const cip30Enabled = config.cip30Enabled;
    const expectedCip30Enabled =
      trustedPackageCluster === 'preprod' ||
      trustedPackageCluster === 'preview' ||
      trustedPackageCluster === 'mainnet-flight';
    if (
      typeof cip30Enabled !== 'boolean' ||
      cip30Enabled !== expectedCip30Enabled
    )
      throw new Error('invalid CIP-30 capability');
    const networkIdentity = network as Partial<{
      cluster: unknown;
      genesisFile: unknown;
      genesisHash: unknown;
    }>;

    const expectedCluster: DappNetworkCluster =
      trustedPackageCluster === 'mainnet-flight'
        ? 'mainnet'
        : trustedPackageCluster;
    if (
      networkIdentity.cluster !== expectedCluster ||
      networkIdentity.genesisFile !== 'genesis.json' ||
      typeof networkIdentity.genesisHash !== 'string' ||
      !/^[0-9a-f]{64}$/u.test(networkIdentity.genesisHash)
    )
      throw new Error('invalid network');

    return Object.freeze({
      cardanoWalletSourceRevision: sourceRevision,
      cip30Enabled,
      dappBrowserPolicy: config.dappBrowserPolicy,
      dappSandboxPackageCluster: trustedPackageCluster,
      dappNetwork: Object.freeze({
        cluster: expectedCluster,
        genesisFile: path.resolve(path.dirname(configPath), 'genesis.json'),
        genesisHash: networkIdentity.genesisHash,
      }),
    });
  } catch {
    throw new Error('Invalid Daedalus configuration');
  }
};

// The faucet a network's entry names, or undefined when it names none or
// names anything other than an https URL.
export const parseFaucetUrl = (
  value: string | undefined
): string | undefined => {
  if (!value) return undefined;
  try {
    return new URL(value).protocol === 'https:' ? value : undefined;
  } catch {
    return undefined;
  }
};

// The host a network's entry names for its newsfeed, or undefined when it names
// none or names anything other than an http or https URL.
export const parseNewsUrl = (value: string | undefined): string | undefined => {
  if (!value) return undefined;
  try {
    const { protocol } = new URL(value);
    return protocol === 'https:' || protocol === 'http:' ? value : undefined;
  } catch {
    return undefined;
  }
};

export type DojoNetwork = {
  name: string;
  magic: number;
  respin: string;
};

// The network a Dojo build runs, from its entry: the name, the magic and the
// respin id, which is the date of the network's genesis as YYYYMMDD. Undefined
// unless all three are present and well formed.
export const parseDojoNetwork = (
  name: string | undefined,
  magic: string | undefined,
  respin: string | undefined
): DojoNetwork | undefined => {
  if (!name || !/^[a-z][a-z0-9_-]*$/.test(name)) return undefined;
  if (!magic || !/^\d+$/.test(magic)) return undefined;
  if (!respin || !/^\d{8}$/.test(respin)) return undefined;
  return { name, magic: Number(magic), respin };
};
