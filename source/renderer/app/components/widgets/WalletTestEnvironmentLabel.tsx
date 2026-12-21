import React, { Component } from 'react';
import { defineMessages, intlShape } from 'react-intl';
import globalMessages from '../../i18n/global-messages';
import {
  formatRespinDate,
  getDojoNetworkName,
} from '../../utils/networkDisplay';
import styles from './WalletTestEnvironmentLabel.scss';
import type { networkType } from '../../types/networkTypes';

export const messages = defineMessages({
  flight: {
    id: 'test.environment.daedalusFlightLabel',
    defaultMessage: '!!!Cardano mainnet - Daedalus Flight',
    description: 'Label for Daedalus Flight with version.',
  },
  testnet: {
    id: 'test.environment.testnetLabel',
    defaultMessage: '!!!Testnet vx',
    description: 'Label for testnet with version.',
  },
  staging: {
    id: 'test.environment.stagingLabel',
    defaultMessage: '!!!Staging vx',
    description: 'Label for staging network with version.',
  },
  shelley_qa: {
    id: 'test.environment.shelleyQaLabel',
    defaultMessage: '!!!Shelley QA',
    description: 'Label for shelley_qa with version.',
  },
  alonzo_purple: {
    id: 'test.environment.alonzoPurpleLabel',
    defaultMessage: '!!!Alonzo Purple',
    description: 'Label for alonzo_purple with version.',
  },
  vasil_dev: {
    id: 'test.environment.vasilDevLabel',
    defaultMessage: '!!!Vasil-Dev',
    description: 'Label for vasil_dev with version.',
  },
  preprod: {
    id: 'test.environment.preprodLabel',
    defaultMessage: '!!!Pre-Prod',
    description: 'Label for preprod with version.',
  },
  preview: {
    id: 'test.environment.previewLabel',
    defaultMessage: '!!!Preview',
    description: 'Label for preview with version.',
  },
  dojo: {
    id: 'test.environment.dojoLabel',
    defaultMessage: '!!!{network} {magic} · {respin}',
    description:
      'Label for the network a Dojo build runs: its name, its network magic and the date of its genesis, as in "Musashi 164 · 2026-12-18".',
  },
  development: {
    id: 'test.environment.developmentLabel',
    defaultMessage: '!!!Development vx',
    description: 'Label for development with version.',
  },
});
type Props = {
  network: networkType;
};
export default class WalletTestEnvironmentLabel extends Component<Props> {
  static contextTypes = {
    intl: intlShape.isRequired,
  };

  render() {
    const { isFlight } = global;
    const { network } = this.props;
    const { intl } = this.context;
    const dojoNetwork =
      !isFlight && network === 'dojo' ? global.dojoNetwork : null;
    const text =
      dojoNetwork != null
        ? intl.formatMessage(messages.dojo, {
            network: getDojoNetworkName(),
            magic: dojoNetwork.magic,
            respin: formatRespinDate(dojoNetwork.respin),
          })
        : intl.formatMessage(
            network === 'dojo' && !isFlight
              ? globalMessages.network_dojo
              : messages[isFlight ? 'flight' : network]
          );
    return <div className={styles.component}>{text}</div>;
  }
}
