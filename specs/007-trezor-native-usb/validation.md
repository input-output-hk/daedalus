# Validation: Native Trezor USB

Worktree: `/home/sam/work/iohk/daedalus/007-trezor-native-usb`, based on
`001-macos-local-release` at `a4d363a2b`. Date: 2026-12-13.

## Automated checks

All development checks run through `nix develop .#default`.

The new USB recovery message uses `!!!` followed by the English source text in
both locale catalogs and extracted default messages. Translation is deferred to
the release translation agent.

I18n follow-up on 2026-12-17: regenerated `translations/messages.json` to replace
the three obsolete Bridge entries with the USB recovery message. Kept the locale
files' generated end-of-file formatting so regeneration produces no differences.
The development rebuild now preserves the native FormatJS binding, matching the
Linux and macOS package builders. Restored the local binding from the pinned
package with its `yarn.lock` integrity verified; its checksum survived shell
initialization and native rebuild. Two successive `yarn i18n:manage` runs passed,
and comparing all locale artifacts and the extraction catalog after the second
run found no changes, matching CI's regeneration check. English `!!!` placeholders
in both locales, shell syntax and `git diff --check` also passed.

- Affected Jest run: **10 suites / 100 tests passed**. Covers native initialization,
  reinitialization listener ordering, transport errors and shutdown, Bridge-free
  remembered-device probing, localized USB recovery, pairing, reconnect, payment,
  submission and the pairing dialog.
- `tsc --noEmit`: passed.
- `NODE_ENV=production webpack -c source/main/webpack.config.js`: passed.
- Prettier on all changed application files/catalogs: passed.
- Native module load: pinned `NodeUsbTransport` and `usb.WebUSB` both loaded
  successfully in the Nix-provided Node runtime. No device communication claimed.
- ESLint initially found one import-order error in the new transport test;
  corrected without changing behavior. Final lint recheck passed (zero errors;
  146 warnings across the selected files). Formatting recheck also passed.
- `git diff --check`: passed.

Pre-commit verification on 2026-12-14: `treefmt` reported zero changes,
`tsc --noEmit` passed, and the full `jest --runInBand --coverage=false` run
passed all 237 suites (3,171 tests passed; 3 skipped).

The development shell emitted an Electron launcher symlink warning because
`node_modules/electron/dist` was absent. This did not prevent native module
rebuild, TypeScript, Jest or webpack. No Electron app launch was attempted.

## Dependency and packaging inspection

Connect 9.7.3 accepts the `NodeUsbTransport` string in its transport factory.
Transport 1.6.3 implements that through `usb.WebUSB` from usb 2.15.0. This bypasses
both Bridge and browser WebUSB. No package or lockfile changes are needed.
Main webpack externalizes Connect and usb. Existing platform builders rebuild
and ship usb's native bindings: `flake/lib/builders/linux.nix`, `darwin.nix` and
`windows.nix`. This is source inspection, not installed-package certification.

## Physical acceptance (pending)

No physical device test or installer certification was performed in this session.
Run the following on actual supported packages with Bridge stopped/uninstalled
and Trezor Suite closed. Record exact package revision, OS, model and firmware.

| Platform | Pair and export key | Verify address | Approve test transaction | Unplug/reconnect and retry | Cancel, busy device, USB permissions | Exit releases USB |
| --- | --- | --- | --- | --- | --- | --- |
| Linux | Pending | Pending | Pending | Pending | Pending | Pending |
| macOS | Pending | Pending | Pending | Pending | Pending | Pending |
| Windows | Pending | Pending | Pending | Pending | Pending | Pending |

Use the existing device support/capability policy; this change does not certify
additional models or activate hardware dApp connector rows.
