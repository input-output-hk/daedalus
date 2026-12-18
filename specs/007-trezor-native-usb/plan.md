# Implementation Plan: Native Trezor USB

**Branch**: `007-trezor-native-usb` | **Date**: 2026-12-13 | **Spec**: [spec.md](spec.md)

## Summary

Explicitly select `transports: ['NodeUsbTransport']` in the shared SDK initializer.
Remove the obsolete `webusb` option and renderer Bridge state. Rename the error
status to `TREZOR_TRANSPORT_FAILURE`, with USB recovery text in EN/JA and no
obsolete install link. Return before device-map mutation on transport-only
errors. Release SDK transports when the main hardware service is disposed.

## Technical Context

TypeScript/Electron desktop, MobX 5, @trezor/connect 9.7.3,
@trezor/transport 1.6.3 and usb 2.15.0. Jest with SWC. Linux/macOS/Windows.
No storage changes. Existing IPC payloads remain intact. The main webpack build
externalizes @trezor/connect and usb; the existing runtime dependency closure
and native rebuild provide the transport. No dependency upgrade is planned.

## Constitution Check

Pass before/after design: spec/plan/tasks precede implementation; sibling worktree
based on the explicitly requested 001 branch; no wallet/release identity or
connector security changes; pinned Nix tools; affected-boundary tests and honest
physical validation gaps. No exceptions.

## Research

Installed Connect 9.7.3 `lib/index.js:initSettings` defaults to BridgeTransport.
`lib/device/TransportList.js` accepts NodeUsbTransport by name.
Transport 1.6.3 `lib/transports/nodeusb.js` uses `usb.WebUSB` through Node/libusb,
not Electron's browser WebUSB chooser. Both packages are already pinned.
Upstream option reference: https://connect.trezor.io/9/methods/other/init/ .
The current upstream major is different; avoid applying its defaults to 9.7.3.
Agentic-nix inventory has no Trezor source and fetch_package does not support npm;
installed pinned source was inspected directly.

## Files and Contracts

- `source/main/trezor/connection.ts`: common initialization policy, regression test.
- `source/main/hardware/HardwareWalletService.ts`: shutdown transport disposal.
- `source/main/ipc/privilegedIpcManifest.ts`: account for the unreadable-device
  error notification using the existing sender and terminal settlement policy.
- `source/renderer/app/stores/HardwareWalletsStore.ts`: remove Bridge gate,
  transport error handling, existing reconnect/pairing suites.
- `source/renderer/app/domains/Wallet.ts`, hardware status component and locale
  catalogs: native transport failure state/copy.
- `.specify/workflows/hardware-wallets.md`: document transport and OS smoke checks.

Transport error events do not identify a physical device and must not enter the
live device map. SDK transport reconnect remains enabled by its pinned default.
Per-device disconnect events retain existing invalidation semantics.
Unreadable-device errors arrive as device events rather than transport errors.
Cancel the pending SDK call and forward a fixed, pathless USB error over the
existing connection channel; never throw from the device-event listener or
forward arbitrary device error text. Unreadable SDK selections also cancel and
notify the renderer. Empty selections cancel only while probing a remembered
path and no interactive SDK call is pending. Calls without a path, signing,
address display and key export keep waiting for a device. Track both kinds of
call with cleanup on success/failure so a background probe cannot cancel an
overlapping interactive operation; no timeout or synthetic selection is added.
Listeners must be installed before initialization. SDK disposal removes all
listeners, so reinitialization accepts a callback to restore listeners after
disposal and before restarting USB discovery.

## Validation

Use `nix develop .#default`: run affected Jest suites, TypeScript noEmit, formatting
and main webpack production build. Inspect packaged native dependency wiring.
Record commands/results and a pending physical smoke matrix in validation.md.
No hardware is assumed available; mocks establish policy and lifecycle, not USB
communication or physical transaction approval.

## Review follow-up (2026-12-17)

Rebase onto master and use its `.specify/` documentation and `specs/README.md`
feature index, preserving the archived index. Cover real SDK unreadable-device
events, selection after discovery, absent-device probes and subsequent retries
in main-process tests; retain renderer failure/map-isolation checks. Extend the
physical acceptance matrix with late connection and repeated pairing. No device
or operator evidence is available, so physical acceptance remains a release gate.
