import React, { Component } from 'react';
import { inject, observer } from 'mobx-react';
import RepairHardwareWalletDialog from '../../../../components/wallet/settings/RepairHardwareWalletDialog';
import type { StoresMap } from '../../../../stores';

type Props = { stores?: StoresMap; onClose: () => void };
type State = { deviceModel: string; isSubmitting: boolean; hasError: boolean };

@inject('stores')
@observer
class RepairHardwareWalletDialogContainer extends Component<Props, State> {
  state = { deviceModel: '', isSubmitting: false, hasError: false };
  private walletId = this.props.stores.wallets.active?.id;
  private mounted = false;
  private inFlight = false;

  componentDidMount() {
    this.mounted = true;
  }
  componentWillUnmount() {
    this.mounted = false;
  }
  componentDidUpdate() {
    if (this.props.stores.wallets.active?.id !== this.walletId)
      this.props.onClose();
  }

  repair = async () => {
    if (this.inFlight || !this.walletId) return;
    this.inFlight = true;
    this.setState({ isSubmitting: true, hasError: false });
    try {
      await this.props.stores.hardwareWallets.repairHardwareWallet(
        this.walletId,
        this.state.deviceModel
      );
      if (this.mounted) this.props.onClose();
    } catch {
      if (this.mounted) this.setState({ hasError: true });
    } finally {
      this.inFlight = false;
      if (this.mounted) this.setState({ isSubmitting: false });
    }
  };

  render() {
    const wallet = this.props.stores.wallets.active;
    if (!wallet || wallet.id !== this.walletId) return null;
    return (
      <RepairHardwareWalletDialog
        walletName={wallet.name}
        {...this.state}
        isSubmitting={
          this.state.isSubmitting ||
          this.props.stores.hardwareWallets.isRepairingHardwareWallet
        }
        onDeviceChange={(deviceModel) =>
          this.setState({ deviceModel, hasError: false })
        }
        onRepair={this.repair}
        onClose={this.props.onClose}
      />
    );
  }
}

export default RepairHardwareWalletDialogContainer;
