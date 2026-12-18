# Feature Specification: Native Trezor USB

**Feature Branch**: `007-trezor-native-usb`
**Created**: 2026-12-13
**Status**: Implemented; physical acceptance pending
**Input**: Replace discontinued Trezor Bridge support with native transport.
**Original base**: `001-macos-local-release` at `a4d363a2b`.
**Current base**: upstream `master` at `c03478261`, rebased 2026-12-17.

## User Scenarios & Testing

### US1 — Use Trezor without Bridge (P1)

A user pairs or reconnects a supported Trezor and signs through the existing
Daedalus UI with no Bridge service installed or running.

**Independent test**: Assert native USB initialization and run existing pairing,
reconnect, exact-signing and cancellation regression tests. Physically pair,
verify an address and approve a transaction with Bridge stopped.

1. Given Bridge is absent, when Daedalus initializes Trezor, then it requests
   direct USB exclusively and can discover a connected supported device.
2. Given remembered Trezor metadata, when discovery runs before any connection
   event, then probing is not gated by a Bridge installation flag.
3. Given reconnect or transport reinitialization, when the user retries, then
   the same native transport configuration is used and existing identity checks
   still apply.

### US2 — Recover from USB problems (P2)

A user sees actionable connection guidance without instructions to install Bridge.

**Independent test**: Inject transport failures and render the status in EN/JA.

1. Given USB transport is unavailable, when connecting fails, then the UI explains
   that USB connection failed and suggests reconnecting, closing other wallet
   apps, and checking USB permissions.
2. Given a transport error with no device path, when its IPC event arrives, then
   no phantom device is stored and no real device is incorrectly marked live.
3. Given disposal of the hardware service, when Daedalus closes, then the SDK
   releases its native USB transport after cancelling pending operations.
4. Given an unreadable USB device (including missing Linux udev permissions),
   when Connect emits `device-connect_unacquired` with an error, then Daedalus
   cancels the pending call and shows USB recovery guidance without storing the
   unreadable device as connected.
5. Given an absent remembered device or an unreadable device already discovered,
   when Connect requests device selection, then an unreadable selection or an
   empty remembered-device probe is cancelled. Interactive calls without a path
   keep waiting and proceed when a readable device is connected. A background
   probe must not cancel an overlapping interactive call.

## Requirements

- FR-001: Initialize and reinitialize Trezor using direct Node USB only; never
  fall back to Bridge or browser USB selection.
- FR-002: Remove Bridge installation state and probe gating from the renderer.
- FR-003: Preserve pairing identities, signing validation, passphrase-on-device,
  cancellation, Ledger behavior and existing connector activation restrictions.
- FR-004: Replace Bridge installation status/copy/links with native USB recovery
  guidance in both locale catalogs and extracted default messages. The creator
  checks English wording for clarity and correctness, with session-user review.
  English locale values have no `!!!` prefix; Japanese values remain
  `!!!English text` until human translation. Source defaults retain the existing
  extraction convention.
- FR-005: Treat transport-only errors separately from device connection records.
- FR-006: Dispose native USB resources on application service shutdown.
- FR-007: Verify the pinned SDK and packaged USB dependency support this path;
  use existing native module packaging where sufficient.

## Edge Cases

No device, busy device (another wallet owns USB), missing OS permissions, device
unplug during signing, reconnect with a changed path, repeated transport errors,
and SDK disposal/reinitialization failures.

## Success Criteria

- SC-001: Automated initialization/reinitialization checks select only native USB.
- SC-002: Pairing/reconnect/signing/cancellation and error regression checks pass.
- SC-003: No application UI or active renderer logic requires Bridge installation.
- SC-004: A release smoke matrix records pairing, address verification, signing,
  unplug/reconnect and USB failure recovery on Linux, macOS and Windows without
  Bridge, including connecting a remembered device after starting unplugged and
  pairing the same physical device twice. Unexecuted rows remain explicitly pending.

## Assumptions and Scope

Keep current supported models and pinned SDK versions. No new device certification
or hardware connector activation is implied. OS USB permissions/drivers still
apply. No wallet metadata migration or IPC contract change is required.
