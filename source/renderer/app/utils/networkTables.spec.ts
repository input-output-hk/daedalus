import {
  NETWORKS,
  networkPrettyNames,
} from '../../../common/types/environment.types';
import type { Network } from '../../../common/types/environment.types';
import {
  NetworkMagics,
  NetworkNameOptions,
} from '../../../common/types/cardano-node.types';
import { NETWORK_TO_ANALYTICS_SITE_ID_MAP } from '../config/analyticsConfig';
import globalMessages from '../i18n/global-messages';
import { messages as sidebarLabels } from '../components/sidebar/SidebarCategoryNetworkInfo';
import { messages as environmentLabels } from '../components/widgets/WalletTestEnvironmentLabel';
import { evaluateNetwork } from '../../../common/utils/environmentCheckers';

// A table keyed by network is read with the running network as the key, and
// react-intl asserts a message id, so a missing member is a crash. Flight is
// evaluated to mainnet before any table is read.
const RUNTIME_NETWORKS = NETWORKS.filter(
  (network): network is Exclude<Network, 'mainnet-flight'> =>
    network !== 'mainnet-flight'
);
const missing = (
  table: Record<string, unknown>,
  exempt: Array<string> = []
): Array<string> =>
  RUNTIME_NETWORKS.filter(
    (network) => !exempt.includes(network) && table[network] == null
  );

describe('tables keyed by Network', () => {
  it('has no network that evaluates to something outside the list', () => {
    NETWORKS.forEach((network) => {
      expect(NETWORKS).toContain(evaluateNetwork(network));
    });
  });

  it('names every network in networkPrettyNames', () => {
    expect(missing(networkPrettyNames)).toEqual([]);
  });

  it('names every network in NetworkNameOptions', () => {
    expect(missing(NetworkNameOptions)).toEqual([]);
  });

  it('gives every network with a ledger identity its magic', () => {
    expect(missing(NetworkMagics, ['development'])).toEqual([]);
  });

  it('has a global network name message for every network', () => {
    const table = Object.fromEntries(
      RUNTIME_NETWORKS.map((network) => [
        network,
        globalMessages[`network_${network}`],
      ])
    );
    expect(missing(table)).toEqual([]);
  });

  it('has a sidebar label for every network', () => {
    expect(missing(sidebarLabels, ['mainnet'])).toEqual([]);
  });

  it('has an environment label for every network', () => {
    expect(missing(environmentLabels, ['mainnet'])).toEqual([]);
  });

  it('has an analytics site for every network that reports analytics', () => {
    expect(missing(NETWORK_TO_ANALYTICS_SITE_ID_MAP, ['dojo'])).toEqual([]);
    expect(NETWORK_TO_ANALYTICS_SITE_ID_MAP).not.toHaveProperty('dojo');
  });
});
