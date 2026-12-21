import { ROUTES } from '../routes-config';
// @ts-ignore ts-migrate(2307) FIXME: Cannot find module '../assets/images/sidebar/walle... Remove this comment to see the full error message
import walletsIcon from '../assets/images/sidebar/wallet-ic.inline.svg';
// @ts-ignore ts-migrate(2307) FIXME: Cannot find module '../assets/images/sidebar/apps... Remove this comment to see the full error message
import appsIcon from '../assets/images/sidebar/apps-ic.inline.svg';
// @ts-ignore ts-migrate(2307) FIXME: Cannot find module '../assets/images/sidebar/setti... Remove this comment to see the full error message
import settingsIcon from '../assets/images/sidebar/settings-ic.inline.svg';
// @ts-ignore ts-migrate(2307) FIXME: Cannot find module '../assets/images/sidebar/paper... Remove this comment to see the full error message
import paperWalletCertificateIcon from '../assets/images/sidebar/paper-certificate-ic.inline.svg';
// @ts-ignore ts-migrate(2307) FIXME: Cannot find module '../assets/images/sidebar/deleg... Remove this comment to see the full error message
import delegationIcon from '../assets/images/sidebar/delegation-ic.inline.svg';
// @ts-ignore ts-migrate(2307) FIXME: Cannot find module '../assets/images/sidebar/deleg... Remove this comment to see the full error message
import delegationProgressIcon from '../assets/images/sidebar/delegation-progress-ic.inline.svg';
// @ts-ignore ts-migrate(2307) FIXME: Cannot find module '../assets/images/sidebar/netwo... Remove this comment to see the full error message
import networkInfoLogo from '../assets/images/sidebar/network-info-logo-cardano-ic.inline.svg';
// @ts-ignore ts-migrate(2307) FIXME: Cannot find module '../assets/images/sidebar/votin... Remove this comment to see the full error message
import votingIcon from '../assets/images/sidebar/voting-ic.inline.svg';
import networkPulseIcon from '../assets/images/sidebar/network-pulse-ic.inline.svg';

export type SidebarCategoryInfo = {
  name: string;
  icon: string;
  route: string;
  tooltipTextId?: string;
};
export const CATEGORIES_BY_NAME = {
  WALLETS: {
    name: 'WALLETS',
    icon: walletsIcon,
    route: ROUTES.WALLETS.ROOT,
    tooltipTextId: 'wallets',
  },
  APPS: {
    name: 'APPS',
    icon: appsIcon,
    route: ROUTES.APPS.ROOT,
    tooltipTextId: 'apps',
  },
  PAPER_WALLET_CREATE_CERTIFICATE: {
    name: 'PAPER_WALLET_CREATE_CERTIFICATE',
    icon: paperWalletCertificateIcon,
    route: ROUTES.PAPER_WALLET_CREATE_CERTIFICATE,
  },
  STAKING_DELEGATION_COUNTDOWN: {
    name: 'STAKING_DELEGATION_COUNTDOWN',
    icon: delegationIcon,
    route: ROUTES.STAKING.COUNTDOWN,
    tooltipTextId: 'staking',
  },
  STAKING: {
    name: 'STAKING',
    icon: delegationProgressIcon,
    route: ROUTES.STAKING.ROOT,
    tooltipTextId: 'staking',
  },
  SETTINGS: {
    name: 'SETTINGS',
    icon: settingsIcon,
    route: ROUTES.SETTINGS.ROOT,
    tooltipTextId: 'settings',
  },
  NETWORK_INFO: {
    name: 'NETWORK_INFO',
    icon: networkInfoLogo,
    route: ROUTES.NETWORK_INFO,
  },
  GOVERNANCE: {
    name: 'GOVERNANCE',
    icon: votingIcon,
    route: ROUTES.GOVERNANCE.ROOT,
    tooltipTextId: 'governance',
  },
  // A Dojo build's network badge, which opens the network pulse.
  NETWORK_PULSE: {
    name: 'NETWORK_PULSE',
    icon: networkPulseIcon,
    route: ROUTES.NETWORK_PULSE,
  },
};
export const CATEGORIES_WITH_DELEGATION_COUNTDOWN = [
  CATEGORIES_BY_NAME.WALLETS,
  CATEGORIES_BY_NAME.APPS,
  CATEGORIES_BY_NAME.STAKING_DELEGATION_COUNTDOWN,
  CATEGORIES_BY_NAME.SETTINGS,
  CATEGORIES_BY_NAME.NETWORK_INFO,
];
export const CATEGORIES_WITHOUT_DELEGATION_COUNTDOWN = [
  CATEGORIES_BY_NAME.WALLETS,
  CATEGORIES_BY_NAME.APPS,
  CATEGORIES_BY_NAME.STAKING,
  CATEGORIES_BY_NAME.SETTINGS,
  CATEGORIES_BY_NAME.NETWORK_INFO,
];
export const CATEGORIES_LIST = [
  CATEGORIES_BY_NAME.WALLETS,
  CATEGORIES_BY_NAME.APPS,
  CATEGORIES_BY_NAME.STAKING_DELEGATION_COUNTDOWN,
  CATEGORIES_BY_NAME.STAKING,
  CATEGORIES_BY_NAME.GOVERNANCE,
  CATEGORIES_BY_NAME.SETTINGS,
  CATEGORIES_BY_NAME.NETWORK_INFO,
  CATEGORIES_BY_NAME.NETWORK_PULSE,
];
export const sidebarConfig = {
  CATEGORIES_BY_NAME,
  CATEGORIES_LIST,
};
export const FUZZY_SEARCH_THRESHOLD = 0.5;
