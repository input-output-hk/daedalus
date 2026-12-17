# Validation: Native Trezor USB

Worktree: `/home/sam/work/iohk/daedalus/007-trezor-native-usb`, based on
`001-macos-local-release` at `a4d363a2b`. Date: 2026-12-13.
Rebased onto upstream `master` at `c03478261` on 2026-12-17.

## Automated checks

All development checks run through `nix develop .#default`.

The USB recovery message uses unprefixed English locale text. The
Japanese locale retains `!!!English text` pending human translation. Source
defaults and extracted default messages retain the existing extraction convention.
This supersedes the earlier instruction to keep the marker in both locales,
which is recorded in the historical checks below. The creator checks that English
strings make sense, and the session user reviews them.

English-copy correction verification: two successive `yarn i18n:manage` runs
passed with no catalog changes on the second run. Checked the exact unprefixed
English value and that the Japanese entry is `!!!` plus that value. Both hardware
status rendering tests, treefmt, documentation validation and `git diff --check`
passed through the pinned development shell. No Japanese translation was added.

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

## Review follow-up validation (2026-12-17)

Addressed the software and documentation issues from
[the review](https://github.com/input-output-hk/daedalus/pull/3515#pullrequestreview-6378533573):
unreadable-device errors cancel SDK calls and notify the renderer instead of
throwing; SDK device-selection requests no longer leave missing/unreadable-device
calls pending. Four additional main-process tests cover those events, absent
remembered-device retries and normal unacquired devices. The new IPC send site is
recorded in the privileged manifest with the existing sender/settlement policy.
The workflow and feature index use current `.specify/` and `specs/` paths; the
archived documentation index matches upstream unchanged. English `!!!` markers
remain intentionally, per the session user's release translation decision.

Checks ran inside `nix develop .#default`:

- `treefmt`: passed.
- `yarn compile`: passed. Restored the unrelated generated declaration change
  in `DappCatalog.scss.d.ts` after compilation.
- `yarn test:jest --runInBand --coverage=false`: **237 suites passed; 3,175 tests
  passed, 3 skipped**. Includes unreadable-device recovery, renderer error state,
  pairing/reconnect/signing and privileged IPC inventory checks.
- `yarn lint`: passed with zero errors and 4,005 warnings.
- `node tests/docs-check.js`: passed over 111 files.
- Two successive `yarn i18n:manage` runs passed; comparison of all locale files
  and `translations/messages.json` after the second run found no changes.
- `NODE_ENV=production ./node_modules/.bin/webpack -c source/main/webpack.config.js`:
  passed.
- `git diff --check`: passed.

The initial full Jest run exposed three missing-cache provenance failures and
the newly added IPC caller missing from the manifest. Updated the manifest and,
with session-user approval, supplied CI's `DAEDALUS_YARN_OFFLINE_CACHE` path,
resolved from `nix eval --raw .#checks.x86_64-linux.jest.configurePhase`. The full
rerun above passed without bypassing any tests or provenance checks.

Physical acceptance remains open: this environment exposes no `/dev/bus/usb`.
No installed-package, real-device or new remote CI result is claimed for these
local changes.

## Late-connection correction (2026-12-17)

[Further review](https://github.com/input-output-hk/daedalus/pull/3515#discussion_r4970048844)
identified that the earlier blanket SDK selection cancellation interrupted
confirmation dialogs opened before the Trezor was plugged in. That policy is
superseded: empty selections now cancel only remembered-path probes when there
is no interactive SDK call pending. Calls without a path keep waiting for a late
connection. Signing, address display and key export are also tracked as
interactive, so an overlapping probe cannot cancel them through the SDK's global
cancel API. Tracking is released on success or failure. Unreadable-device
cancellation and renderer recovery guidance are retained.

Six additional test cases cover null/undefined paths and late connection,
unreadable selections without a path, overlapping probe/discovery and
probe/signing calls, and cleanup after an interactive rejection. These use SDK
mocks, not physical devices. English `!!!` markers remain per the session user's
instruction; no locale files or dependency pins changed.

Checks ran through `nix develop .#default`, using CI's pinned offline cache for
the capability provenance tests:

- `treefmt` and `./node_modules/.bin/tsc --noEmit`: passed.
- `yarn test:jest --runInBand --coverage=false`: **237 suites passed; 3,181 tests
  passed, 3 skipped**.
- Lint initially rejected a `void` expression in a new test. Corrected the
  promise observer, then reran TypeScript and the affected Jest suite:
  **17 tests passed**.
- `yarn lint`: passed with zero errors and 4,005 warnings after that correction.
- `node tests/docs-check.js`: passed.
- `NODE_ENV=production ./node_modules/.bin/webpack -c source/main/webpack.config.js`:
  passed.
- `git diff --check`: passed.

The physical matrix below includes late connection after opening send,
delegation and voting confirmations. Those operator checks remain pending.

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
For Linux permission recovery, remove/disable the applicable Trezor udev rules
in a controlled test environment and reconnect. Confirm the USB recovery message
appears and the pending operation ends; restore permissions and confirm retry
succeeds. Test both discovery during a call and retry after unreadable discovery.

| Platform | Pair and export key | Verify address | Approve test transaction | Unplug/reconnect and retry | Cancel, busy device, USB permissions | Exit releases USB |
| --- | --- | --- | --- | --- | --- | --- |
| Linux | Pending | Pending | Pending | Pending | Pending | Pending |
| macOS | Pending | Pending | Pending | Pending | Pending | Pending |
| Windows | Pending | Pending | Pending | Pending | Pending | Pending |

Additional acceptance requested in review:

| Platform | Start unplugged, then connect remembered Trezor | Pair the same device twice | Open confirmation unplugged, then connect (send / delegation / voting) |
| --- | --- | --- | --- |
| Linux | Pending | Pending | Pending / Pending / Pending |
| macOS | Pending | Pending | Pending / Pending / Pending |
| Windows | Pending | Pending | Pending / Pending / Pending |

For late connection, restart Daedalus with an existing pairing and the Trezor
unplugged. Connect it after startup and verify discovery and the normal paired
operation recover. For repeated pairing, perform two explicit pairing/account
key exports with the same device, covering transport disposal/reinitialization.
Record both results separately. No physical acceptance is inferred from mocked
cancellation/retry tests.

For each confirmation flow, open the dialog for an already paired Trezor while
it is unplugged. Verify it continues asking for the device, plug it in, and
complete the normal on-device confirmation without closing/reopening the dialog.
Record send, delegation and voting separately. These UI/device results remain
pending; synthetic late-connection tests do not certify the physical flows.

Use the existing device support/capability policy; this change does not certify
additional models or activate hardware dApp connector rows.
