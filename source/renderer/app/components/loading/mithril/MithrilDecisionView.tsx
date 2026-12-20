import React from 'react';
import { intlShape } from 'react-intl';
import { Button } from 'react-polymorph/lib/components/Button';
import { ButtonSkin } from 'react-polymorph/lib/skins/simple/ButtonSkin';
import type { Intl } from '../../../types/i18nTypes';
import messages from './MithrilBootstrap.messages';
import { MITHRIL_DECISION_HEADING_ID } from './accessibilityIds';
import styles from './MithrilDecisionView.scss';

interface Props {
  // A rebuild removed the old blockchain data and did not finish
  chainRemoved?: boolean;
  // A Mithril install began changing the blockchain data and did not finish,
  // without removing old data
  installUnfinished?: boolean;
  // False when the watchdog has no Mithril configuration: only the sync from
  // genesis is offered
  offersMithril?: boolean;
  onAccept(): void;
  onDecline(): void;
}

interface Context {
  intl: Intl;
}

function MithrilDecisionView(
  {
    chainRemoved,
    installUnfinished,
    offersMithril = true,
    onAccept,
    onDecline,
  }: Props,
  { intl }: Context
) {
  return (
    <div className={styles.root}>
      <div className={styles.header}>
        <h1 id={MITHRIL_DECISION_HEADING_ID}>
          {intl.formatMessage(
            offersMithril ? messages.title : messages.genesisOnlyTitle
          )}
        </h1>
        {chainRemoved && (
          <p>{intl.formatMessage(messages.decisionChainRemovedNotice)}</p>
        )}
        {!chainRemoved && installUnfinished && (
          <p>{intl.formatMessage(messages.decisionInstallUnfinishedNotice)}</p>
        )}
        <p>
          {intl.formatMessage(
            offersMithril
              ? messages.description
              : messages.genesisOnlyDescription
          )}
        </p>
      </div>

      <div className={styles.actions}>
        <Button
          className={styles.secondaryAction}
          skin={ButtonSkin}
          label={intl.formatMessage(messages.decline)}
          onClick={onDecline}
        />
        {offersMithril && (
          <Button
            className={styles.primaryAction}
            skin={ButtonSkin}
            label={intl.formatMessage(messages.accept)}
            onClick={onAccept}
          />
        )}
      </div>
    </div>
  );
}

MithrilDecisionView.contextTypes = {
  intl: intlShape.isRequired,
};

export default MithrilDecisionView;
