import React, { Component, Fragment } from 'react';
import { Provider, observer } from 'mobx-react';
import { History } from 'history';
import { ThemeProvider } from 'react-polymorph/lib/components/ThemeProvider';
import { SimpleSkins } from 'react-polymorph/lib/skins/simple';
import { SimpleDefaults } from 'react-polymorph/lib/themes/simple';
import { Router } from 'react-router-dom';
import { IntlProvider } from 'react-intl';
import { Routes } from './Routes';
import { daedalusTheme } from './themes/daedalus';
import { themeOverrides } from './themes/overrides';
import translations from './i18n/translations';
import { logger } from './utils/logging';
import ThemeManager from './ThemeManager';
import AboutDialog from './containers/static/AboutDialog';
import DaedalusDiagnosticsDialog from './containers/status/DaedalusDiagnosticsDialog';
import NotificationsContainer from './containers/notifications/NotificationsContainer';
import NewsOverlayContainer from './containers/news/NewsOverlayContainer';
import { DIALOGS } from '../../common/ipc/constants';
import type { StoresMap } from './stores';
import type { ActionsMap } from './actions';
import NewsFeedContainer from './containers/news/NewsFeedContainer';
import ToggleRTSFlagsDialogContainer from './containers/knownIssues/ToggleRTSFlagsDialogContainer';
import RTSFlagsRecommendationOverlayContainer from './containers/knownIssues/RTSFlagsRecommendationOverlayContainer';
import { MenuUpdater } from './containers/MenuUpdater';
import { AnalyticsProvider } from './components/analytics';
import { AnalyticsTracker } from './analytics';
import WalletApprovalContainer from './containers/transactions/WalletApprovalContainer';

@observer
class App extends Component<{
  stores: StoresMap;
  actions: ActionsMap;
  history: History;
}> {
  componentDidMount() {
    // Loads app's global environment variables into AppStore via ipc
    // @ts-ignore ts-migrate(2554) FIXME: Expected 1 arguments, but got 0.
    this.props.actions.app.initAppEnvironment.trigger();
  }

  render() {
    const { stores, actions, history } = this.props;
    const { app, walletApproval } = stores;
    const { isActiveDialog, isSetupPage } = app;
    const locale = stores.profile.currentLocale;
    const { currentTheme } = stores.profile;

    const themeVars = require(`./themes/daedalus/${currentTheme}.ts`).default;

    const { ABOUT, DAEDALUS_DIAGNOSTICS, TOGGLE_RTS_FLAGS_MODE } = DIALOGS;
    const canShowNews = !isSetupPage; // Active page is not "Language Selection" or "Terms of Use"

    // Daedalus is not shutting down
    if (document.documentElement) {
      document.documentElement.lang = locale;
      // Names the theme for the rules that draw a texture under it
      document.documentElement.dataset.theme = currentTheme;
    }

    return (
      <Fragment>
        {/* @ts-ignore ts-migrate(2769) FIXME: No overload matches this call. */}
        <ThemeManager variables={themeVars} />
        <Provider stores={stores} actions={actions}>
          <MenuUpdater stores={stores} />
          <ThemeProvider
            theme={daedalusTheme}
            skins={SimpleSkins}
            variables={SimpleDefaults}
            themeOverrides={themeOverrides}
          >
            <IntlProvider
              {...{
                locale,
                key: locale,
                messages: translations[locale],
              }}
            >
              <Fragment>
                <Router history={history}>
                  <Routes />
                </Router>
                {[
                  // @ts-ignore ts-migrate(2345) FIXME: Argument of type 'string' is not assignable to par... Remove this comment to see the full error message
                  isActiveDialog(ABOUT) && <AboutDialog key="aboutDialog" />,
                  // @ts-ignore ts-migrate(2345) FIXME: Argument of type 'string' is not assignable to par... Remove this comment to see the full error message
                  isActiveDialog(DAEDALUS_DIAGNOSTICS) && (
                    <DaedalusDiagnosticsDialog key="daedalusDiagnosticsDialog" />
                  ),
                  // @ts-ignore ts-migrate(2345) FIXME: Argument of type 'string' is not assignable to par... Remove this comment to see the full error message
                  isActiveDialog(TOGGLE_RTS_FLAGS_MODE) && (
                    <ToggleRTSFlagsDialogContainer key="toggleRTSFlagsDialog" />
                  ),
                ]}
                {global.cip30Enabled && walletApproval.current && (
                  <WalletApprovalContainer
                    key={walletApproval.current.requestId}
                    assetDetails={stores.assets.details}
                    request={walletApproval.current}
                    result={walletApproval.result}
                    receipts={walletApproval.receiptDetails}
                    deciding={walletApproval.deciding}
                    phase={walletApproval.phase}
                    activeItemIndex={walletApproval.activeItemIndex}
                    submissionAuthorized={walletApproval.submissionAuthorized}
                    cancelling={walletApproval.cancelling}
                    onApprove={walletApproval.approve}
                    onSubmit={walletApproval.submit}
                    onReject={walletApproval.reject}
                    onCancel={walletApproval.cancel}
                    onDismiss={walletApproval.dismissResult}
                    onViewTransaction={walletApproval.viewTransaction}
                  />
                )}
                <RTSFlagsRecommendationOverlayContainer />
                <NotificationsContainer />
                {canShowNews && [
                  <NewsFeedContainer key="newsFeedList" />,
                  <NewsOverlayContainer key="newsFeedOverlay" />,
                ]}
              </Fragment>
            </IntlProvider>
          </ThemeProvider>
        </Provider>
      </Fragment>
    );
  }
}

export default App;
