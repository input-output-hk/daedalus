import React, { Component } from 'react';
import { inject, observer } from 'mobx-react';
import MainLayout from '../MainLayout';
import NetworkPulse from '../../components/network-pulse/NetworkPulse';
import { getDojoNetworkName } from '../../utils/networkDisplay';
import {
  MIN_THROUGHPUT_SECONDS,
  PULSE_POLL_MS,
  PULSE_WINDOW_MS,
} from '../../utils/networkPulse';
import type { InjectedProps } from '../../types/injectedPropsType';

// A Dojo build's network pulse. The node's metrics are read only while this
// page is mounted.
@inject('stores')
@observer
class NetworkPulsePage extends Component<InjectedProps> {
  static defaultProps = {
    actions: null,
    stores: null,
  };

  componentDidMount() {
    this.props.stores.networkPulse.startReading();
  }

  componentWillUnmount() {
    this.props.stores.networkPulse.stopReading();
  }

  render() {
    const { networkPulse } = this.props.stores;
    return (
      <MainLayout>
        <NetworkPulse
          networkName={getDojoNetworkName()}
          status={networkPulse.status}
          pollSeconds={PULSE_POLL_MS / 1000}
          windowMs={PULSE_WINDOW_MS}
          minThroughputSeconds={MIN_THROUGHPUT_SECONDS}
          latestReadingAt={networkPulse.latestReadingAt}
          throughput={networkPulse.throughput}
          praos={networkPulse.praos}
          maxBlockBodySize={networkPulse.blockBodyLimit}
          blockBodyLimitSource={networkPulse.blockBodyLimitSource}
          blocks={networkPulse.blocks}
          endorsements={networkPulse.endorsements}
          hasThroughputMetrics={networkPulse.hasThroughputMetrics}
          hasBlockMetrics={networkPulse.hasBlockMetrics}
          hasLeiosMetrics={networkPulse.hasLeiosMetrics}
          isCatchingUp={networkPulse.isCatchingUp}
          propagation={networkPulse.propagation}
        />
      </MainLayout>
    );
  }
}

export default NetworkPulsePage;
