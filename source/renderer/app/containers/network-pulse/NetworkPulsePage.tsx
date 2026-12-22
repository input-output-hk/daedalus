import React, { Component } from 'react';
import { inject, observer } from 'mobx-react';
import MainLayout from '../MainLayout';
import NetworkPulse from '../../components/network-pulse/NetworkPulse';
import { getDojoNetworkName } from '../../utils/networkDisplay';
import type { InjectedProps } from '../../types/injectedPropsType';

// A Dojo build's network pulse, shown from the readings the store keeps
// while the application runs.
@inject('stores')
@observer
class NetworkPulsePage extends Component<InjectedProps> {
  static defaultProps = {
    actions: null,
    stores: null,
  };

  render() {
    const { networkPulse, profile } = this.props.stores;
    return (
      <MainLayout>
        <NetworkPulse
          theme={profile.currentTheme}
          networkName={getDojoNetworkName()}
          status={networkPulse.status}
          latestReadingAt={networkPulse.latestReadingAt}
          throughput={networkPulse.throughput}
          measuredSeconds={networkPulse.measuredSeconds}
          praos={networkPulse.praos}
          blockBodyLimit={networkPulse.blockBodyLimit}
          blockBodyLimitSource={networkPulse.blockBodyLimitSource}
          timeline={networkPulse.timeline}
          figures={networkPulse.figures}
          readingsSince={networkPulse.readingsSince}
          lastTransactionsAt={networkPulse.lastTransactionsAt}
          hasThroughputMetrics={networkPulse.hasThroughputMetrics}
          hasBlockMetrics={networkPulse.hasBlockMetrics}
          isCatchingUp={networkPulse.isCatchingUp}
          propagation={networkPulse.propagation}
        />
      </MainLayout>
    );
  }
}

export default NetworkPulsePage;
