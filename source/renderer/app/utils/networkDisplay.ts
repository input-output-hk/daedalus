import { upperFirst } from 'lodash';
import globalMessages from '../i18n/global-messages';

type FormatMessage = (
  descriptor: Record<string, any>,
  values?: Record<string, any>
) => string;

// The respin id is the date of the network's genesis as YYYYMMDD; people read
// it as an ISO date.
export const formatRespinDate = (respin: string): string =>
  respin.replace(/^(\d{4})(\d{2})(\d{2})$/, '$1-$2-$3');

// The network's own name, as its entry gives it ("musashi" is Musashi).
export const getDojoNetworkName = (): string | undefined => {
  const { dojoNetwork } = global;
  return dojoNetwork ? upperFirst(dojoNetwork.name) : undefined;
};

// The name a Dojo build shows for the network it runs, in place of the
// product's name, which is also the cluster's id.
export const getNetworkDisplayName = (
  formatMessage: FormatMessage,
  network: string
): string => {
  const name = network === 'dojo' ? getDojoNetworkName() : undefined;
  return name != null
    ? name
    : formatMessage(globalMessages[`network_${network}`]);
};
