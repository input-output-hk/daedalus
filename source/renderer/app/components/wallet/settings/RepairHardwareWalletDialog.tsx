import React, { Component } from 'react';
import { defineMessages, intlShape } from 'react-intl';
import { Select } from 'react-polymorph/lib/components/Select';
import Dialog from '../../widgets/Dialog';
import DialogCloseButton from '../../widgets/DialogCloseButton';
import globalMessages from '../../../i18n/global-messages';
import { repairDeviceOptions } from '../../../services/HardwareWalletRepairService';
import styles from './RepairHardwareWalletDialog.scss';

const messages = defineMessages({
  title: {
    id: 'wallet.settings.repairHardwareWallet.title',
    defaultMessage: '!!!Repair hardware wallet',
    description:
      'Title and submit button for restoring a missing hardware wallet pairing.',
  },
  description: {
    id: 'wallet.settings.repairHardwareWallet.description',
    defaultMessage:
      '!!!If this wallet was originally paired with a hardware wallet, select the device you used. This restores its connection settings. Reconnect your device afterward to use the wallet.',
    description:
      'Explains when hardware wallet repair is appropriate and the reconnect step.',
  },
  device: {
    id: 'wallet.settings.repairHardwareWallet.device',
    defaultMessage: '!!!Hardware wallet model',
    description:
      'Label for the device model selector in hardware wallet repair.',
  },
  chooseDevice: {
    id: 'wallet.settings.repairHardwareWallet.chooseDevice',
    defaultMessage: '!!!Select your device',
    description: 'Empty initial choice in the hardware wallet model selector.',
  },
  error: {
    id: 'wallet.settings.repairHardwareWallet.error',
    defaultMessage:
      '!!!Unable to repair this wallet. Check that the wallet service is connected and try again. If it is already paired, reopen the wallet.',
    description:
      'Retryable hardware wallet repair failure without exposing backend errors or keys.',
  },
});

type Props = {
  walletName: string;
  deviceModel: string;
  isSubmitting: boolean;
  hasError: boolean;
  onDeviceChange: (value: string) => void;
  onRepair: () => void;
  onClose: () => void;
};

export default class RepairHardwareWalletDialog extends Component<Props> {
  static contextTypes = { intl: intlShape.isRequired };

  render() {
    const { intl } = this.context;
    const {
      walletName,
      deviceModel,
      isSubmitting,
      hasError,
      onDeviceChange,
      onRepair,
      onClose,
    } = this.props;
    const canSubmit = repairDeviceOptions.some(
      ({ value }) => value === deviceModel
    );
    return (
      <Dialog
        title={intl.formatMessage(messages.title)}
        subtitle={walletName}
        onClose={isSubmitting ? undefined : onClose}
        closeOnOverlayClick={!isSubmitting}
        closeButton={
          isSubmitting ? null : <DialogCloseButton onClose={onClose} />
        }
        actions={[
          {
            label: intl.formatMessage(globalMessages.cancel),
            onClick: onClose,
            disabled: isSubmitting,
          },
          {
            label: intl.formatMessage(messages.title),
            onClick: onRepair,
            primary: true,
            disabled: isSubmitting || !canSubmit,
          },
        ]}
      >
        <div className={styles.component} aria-busy={isSubmitting}>
          <p>{intl.formatMessage(messages.description)}</p>
          {/* Select renders the associated input inside this label. */}
          {/* eslint-disable-next-line jsx-a11y/label-has-associated-control */}
          <label>
            {intl.formatMessage(messages.device)}
            <Select
              id="hardware-wallet-repair-model"
              placeholder={intl.formatMessage(messages.chooseDevice)}
              allowBlank
              hasSearch={false}
              value={deviceModel}
              disabled={isSubmitting}
              options={repairDeviceOptions.map(({ value, label }) => ({
                value,
                label,
              }))}
              onChange={onDeviceChange}
            />
          </label>
          {hasError && (
            <p className={styles.error} role="alert">
              {intl.formatMessage(messages.error)}
            </p>
          )}
        </div>
      </Dialog>
    );
  }
}
