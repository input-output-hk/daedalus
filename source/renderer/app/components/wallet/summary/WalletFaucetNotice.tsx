import React, { Component } from 'react';
import { observer } from 'mobx-react';
import { defineMessages, intlShape } from 'react-intl';
import BigNumber from 'bignumber.js';
import BorderedBox from '../../widgets/BorderedBox';
import { ExternalLinkButton } from '../../widgets/ExternalLinkButton';
import styles from './WalletFaucetNotice.scss';

const messages = defineMessages({
  text: {
    id: 'wallet.summary.faucet.text',
    defaultMessage:
      '!!!This wallet has no ada yet. Request test ada for it from the network faucet.',
    description:
      'Text beside the faucet link on the wallet summary page, shown when the wallet is synced and its balance is zero',
  },
  linkLabel: {
    id: 'wallet.summary.faucet.linkLabel',
    defaultMessage: '!!!Open faucet',
    description:
      'Label of the button on the wallet summary page that opens the network faucet in the browser',
  },
});

type FaucetNoticeState = {
  faucetUrl: string | undefined;
  isSynced: boolean;
  amount: BigNumber;
};

// The notice is offered only by a build whose network has a faucet, and only
// for a wallet that is synced and holds nothing.
export const isFaucetNoticeShown = ({
  faucetUrl,
  isSynced,
  amount,
}: FaucetNoticeState): boolean =>
  Boolean(faucetUrl) && isSynced && amount.isZero();

type Props = FaucetNoticeState & {
  onOpenExternalLink: (url: string) => void;
};

@observer
class WalletFaucetNotice extends Component<Props> {
  static contextTypes = {
    intl: intlShape.isRequired,
  };

  render() {
    const { faucetUrl, isSynced, amount, onOpenExternalLink } = this.props;
    const { intl } = this.context;
    if (!isFaucetNoticeShown({ faucetUrl, isSynced, amount })) return null;
    return (
      <div className={styles.component}>
        <BorderedBox>
          <div className={styles.container}>
            <p className={styles.text}>{intl.formatMessage(messages.text)}</p>
            <ExternalLinkButton
              label={intl.formatMessage(messages.linkLabel)}
              onClick={() => onOpenExternalLink(faucetUrl)}
            />
          </div>
        </BorderedBox>
      </div>
    );
  }
}

export default WalletFaucetNotice;
