# Tasks: Native Trezor USB

Dependencies: T001 → T002 → T003 → T004 → T005. Spec and plan reviewed for
requirement coverage; no unresolved architecture decision.

- [x] T001 Specify behavior, inspect pinned transport implementation and packaging,
  and record the design in spec.md and plan.md.
- [x] T002 [US1] Select native USB in source/main/trezor/connection.ts, release SDK
  resources in HardwareWalletService.ts, and test init/reinit/shutdown policy.
- [x] T003 [US1] Remove Bridge probing gates in HardwareWalletsStore.ts and add
  regression coverage for remembered Trezor discovery.
- [x] T004 [US2] Handle pathless errors before device mutation, rename failure
  status/copy in domains/Wallet.ts, HardwareWalletStatus.tsx and locale catalogs;
  test error state and localized guidance.
- [x] T005 Run affected Jest, TypeScript, formatting and main webpack checks;
  update .specify/workflows/hardware-wallets.md and validation.md with results and
  pending physical Linux/macOS/Windows smoke steps.

- [x] T006 [US2] Cancel unreadable-device calls, forward USB recovery failures,
  and handle SDK selection requests without leaving pending probes. Test the
  real device-event shape, already-unreadable devices and absent-device retries.
- [x] T007 Rebase onto master, remove the residual `.agent/` index and link the
  feature and updated workflow through the current Spec Kit documentation.
- [x] T008 Run application checks and stable i18n generation; record results and
  add physical late-connection/repeated-pairing acceptance steps.
- [ ] T009 Operator: complete the physical Linux/macOS/Windows matrix, including
  late connection and repeated pairing. Requires real devices and packages;
  automated tests do not satisfy this gate.
- [x] T010 Preserve interactive SDK device waits while limiting empty-selection
  cancellation to remembered-path probes; cover late connection, overlapping
  probe/interactive calls and cleanup after failures.
- [x] T011 Re-run application checks and update review validation evidence.
- [x] T012 Finalize the English recovery message without `!!!`, retain the
  Japanese translation marker, and verify stable catalogs and status rendering.
