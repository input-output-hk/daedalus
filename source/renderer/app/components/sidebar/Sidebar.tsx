import React from 'react';
import { observer } from 'mobx-react';
import classNames from 'classnames';
import styles from './Sidebar.scss';
import { shouldShowWalletSubMenu } from './helpers';
import SidebarCategory from './SidebarCategory';
import SidebarCategoryNetworkInfo from './SidebarCategoryNetworkInfo';
import SidebarCategoryNetworkPulse from './SidebarCategoryNetworkPulse';
import { pulseDrawing } from '../network-pulse/networkPulseDrawing';
import SidebarWalletsMenu from './wallets/SidebarWalletsMenu';
import { CATEGORIES_BY_NAME } from '../../config/sidebarConfig';
import { ROUTES } from '../../routes-config';
import type { SidebarMenus } from './types';
import type { networkType } from '../../types/networkTypes';
import type { SidebarCategoryInfo } from '../../config/sidebarConfig';

type Props = {
  menus: SidebarMenus;
  categories: Array<SidebarCategoryInfo>;
  activeSidebarCategory: string;
  isShowingSubMenus: boolean;
  pathname: string;
  network: networkType;
  currentTheme?: string;
  onActivateCategory: (...args: Array<any>) => any;
  onAddWallet: (...args: Array<any>) => any;
  isShelleyActivated: boolean;
};

const getCategoryContent = (categoryName: string, network) => {
  if (categoryName === 'NETWORK_INFO')
    return <SidebarCategoryNetworkInfo network={network} />;
  if (categoryName === 'NETWORK_PULSE') return <SidebarCategoryNetworkPulse />;
  return null;
};

// The network pulse badge is drawn as the page it opens is.
const withThemeIcon = (
  category: SidebarCategoryInfo,
  currentTheme: string
): SidebarCategoryInfo =>
  category.name === 'NETWORK_PULSE'
    ? { ...category, icon: pulseDrawing(currentTheme).badgeIcon }
    : category;

function Sidebar({
  menus,
  categories,
  activeSidebarCategory,
  pathname,
  isShowingSubMenus = false,
  onAddWallet,
  isShelleyActivated,
  onActivateCategory,
  network,
  currentTheme,
}: Props) {
  const hasSubMenu = shouldShowWalletSubMenu({
    activeSidebarCategory,
    walletRoute: CATEGORIES_BY_NAME.WALLETS.route,
    menus,
  });
  const isMinimized = !isShowingSubMenus || !hasSubMenu;
  const sidebarStyles = classNames(
    styles.component,
    isMinimized && styles.minimized
  );
  return (
    <div className={sidebarStyles}>
      <div className={styles.minimized}>
        {categories.map((category: SidebarCategoryInfo) => {
          const content = getCategoryContent(category.name, network);
          const isActive = activeSidebarCategory === category.route;
          return (
            <SidebarCategory
              key={category.name}
              category={withThemeIcon(category, currentTheme)}
              isActive={isActive}
              onClick={onActivateCategory}
              content={content}
            />
          );
        })}
      </div>
      {hasSubMenu && (
        <SidebarWalletsMenu
          wallets={menus?.wallets?.items || []}
          onAddWallet={onAddWallet}
          onWalletItemClick={menus?.wallets?.actions.onWalletItemClick}
          isActiveWallet={(id) => id === menus?.wallets?.activeWalletId}
          isAddWalletButtonActive={pathname === ROUTES.WALLETS.ADD}
          isShelleyActivated={isShelleyActivated}
          visible={isShowingSubMenus}
          onWalletSortBy={menus?.wallets?.actions.onWalletSortBy}
          sortBy={menus?.wallets?.walletSortConfig?.sortBy}
          sortOrder={menus?.wallets?.walletSortConfig?.sortOrder}
          searchValue={menus?.wallets?.searchValue}
          onSearch={menus?.wallets?.actions.onSearch}
        />
      )}
    </div>
  );
}

export default observer(Sidebar);
