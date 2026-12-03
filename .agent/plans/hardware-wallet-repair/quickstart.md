# Hardware wallet repair smoke test

Branch/worktree: `hardware-wallet-repair` at
`/home/sam/work/iohk/daedalus/hardware-wallet-repair`.

Use a disposable known hardware wallet with a missing Daedalus pairing record.
Do not delete a real user's config to set up a test. The UI deliberately relies
on the user's device selection; it cannot identify a vendor from a public key.

1. Launch this worktree in the project's Nix development environment.
2. Select the affected Shelley wallet. The spending-password warning should
   include "Was this a hardware wallet? Repair it" below "Set a password".
3. Open repair. Verify the selected wallet's name, explanation and empty model
   selector. Submission should be disabled until choosing a model.
4. Cancel. Verify nothing was written and the password action still works.
5. Open repair, choose the original model and submit. Verify the warning
   disappears. Only that wallet's network-scoped HARDWARE-WALLETS record should
   be added, with the backend account key split into public key and chain code
   and a device with no fabricated identity, path or saved connection status.
6. Restart Daedalus and select the same wallet. Verify it remains a hardware
   wallet. Reconnect the correct device through the normal flow and verify a
   receive address on the physical device.
7. Verify another wallet's metadata and both backend wallet identities and
   balances were not changed. Repeat with the other implemented vendor.
8. With the repaired Model T wallet selected and the device connected, prepare
   a preview-network send. Check that the physical device presents approval.
   Native sending should recover the live path even if the saved path was
   absent or stale; check the persisted device path and firmware afterward.
   Check transaction history before retrying any failed submission.
9. Check that old disconnected fields are removed from pairing and recognized
   device records on load and stay absent after metadata updates. Unplug the
   device: sidebar availability should change immediately and sending should
   require reconnection. Restart with the device unplugged to check that saved
   metadata cannot make it appear connected.

Automated checks cover backend-read/key-validation failures, existing pairings,
wallet changes during reads, duplicate submissions, cancellation before repair,
localized retry and the existing wallet settings/pairing UI. Physical transport
behavior and persistence across a real restart remain unverified here.

## Development validation

For signing diagnostics, restart this worktree and filter console/log output
by `[HW-TX]`. The main-process console and application log contain device request,
response and witness validation stages. Renderer DevTools contains signing IPC,
native execution errors and backend submission checkpoints. Capture these after
one failed attempt; no raw signed transaction or witness payload is printed.

The worktree currently links to master's installed node_modules. Nix dev-shell
hooks rebuild native modules, so do not run concurrent hooks against that shared
directory. No package or lockfile changes are needed for this feature.

```bash
yarn test:jest --runInBand --coverage=false \
  source/renderer/app/services/HardwareWalletRepairService.spec.ts \
  source/renderer/app/components/wallet/settings/SetWalletPassword.repair.spec.tsx \
  source/renderer/app/api/api.wallets.spec.ts \
  source/renderer/app/stores/HardwareWalletsStore.pairing.spec.ts \
  source/renderer/app/stores/HardwareWalletsStore.trezorReconnect.spec.ts \
  source/renderer/app/stores/HardwareWalletsStore.payment.spec.ts \
  source/main/hardware/HardwareWalletService.spec.ts \
  source/renderer/app/stores/WalletSettingsStore.spec.ts \
  source/renderer/app/components/wallet/WalletConnectDialog.spec.tsx
yarn compile
yarn i18n:manage
```
