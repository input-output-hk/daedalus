import React from 'react';
import { injectIntl } from 'react-intl';
import type { Intl } from '../../types/i18nTypes';
import { getDojoNetworkName } from '../../utils/networkDisplay';
import { messages } from '../network-pulse/NetworkPulse';
import styles from './SidebarCategoryNetworkInfo.scss';

// The label a Dojo build's network badge shows when it opens: the title of
// the page it leads to.
function SidebarCategoryNetworkPulse({ intl }: { intl: Intl }) {
  const network = getDojoNetworkName();
  return (
    <div className={styles.component}>
      {network
        ? intl.formatMessage(messages.title, { network })
        : intl.formatMessage(messages.titleWithoutNetwork)}
    </div>
  );
}

export default injectIntl(SidebarCategoryNetworkPulse);
