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
  update .agent/workflows/hardware-wallets.md and validation.md with results and
  pending physical Linux/macOS/Windows smoke steps.
