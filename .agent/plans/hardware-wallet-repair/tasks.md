# Tasks

- [x] T001 Specify user stories, data contract, constraints and validation.
- [x] T002 [US1] Add password-free extended account public key API request.
- [x] T003 [US1] Add validated device descriptors and guarded store repair.
- [x] T004 [US1] Add warning action, device selector and repair dialog.
- [x] T005 [US2] Cover failures, races, duplicate requests and UI interaction.
- [x] T006 Add English/Japanese text and sync localization catalogs.
- [x] T007 Run focused validation; document physical smoke checks and limits.
- [x] T008 Reconnect repaired native Trezor pairings before signing, with
  ambiguity and stale-connection regression coverage.
- [x] T009 Add application-log checkpoints for device request,
  response, proof verification, transaction assembly and submission failures.
- [x] T010 Remove persisted connection flags, migrate readers/writers and
  validate live state, sidebar reactivity, reconnection and cancellation.
- [x] T011 Accept null as an absent Shelley witness chain code from Trezor;
  retain format, ownership and cryptographic proof checks.
- [x] T012 Wrap the post-await Ledger discovery map update in a MobX action
  and verify observed connection state under production action enforcement.
- [x] T013 Resolve live Ledger models independently of remembered model labels;
  refresh metadata/capability from the live device and retain account proof checks.
- [x] T014 Move master's fetch/update hardware-classification fix into this
  branch, preserving existing account-key API tests. Single-wallet responses
  read pairing metadata just as wallet lists do. All 19 focused API/settings
  tests pass; TypeScript, formatting and lint checks cover the moved changes.

T013 validation: 69 tests pass in native payments, Trezor reconnect, sidebar
and main hardware service suites. Flex-to-Nano-X reuse covers matching/stale
paths, live model capability evidence, unchanged account key, locked app and
ambiguous multiple Ledgers. Main-process account-derived signature proof checks
remain unchanged. Shared-mnemonic devices are compatible wallet signers; the
stored model is device metadata, not wallet identity. User confirmed the Nano X
works with the same-mnemonic wallet after these changes.

T012 validation: all 55 tests pass in the native payment, Trezor reconnect and
sidebar suites. Nano X discovery insertion/replacement and request rejection
are covered with the live map observed and enforceActions observed/always.
Other live-map mutations remain in the synchronous connection-status action.
User confirmed Nano X works after T012 and T013.

T011 validation: logs show successful signing, matching body hash, one expected
Shelley witness and chainCode null, rejected at the format stage. Accept null
and undefined only as absence. All 10 hardware service tests pass, including
real signature verification of the null-field response and rejection of a
tampered signature with null. TypeScript, formatting and whitespace checks pass;
lint has no errors. A fresh physical send is still needed.

T010 implementation: pairing and device reads delete obsolete top-level and
nested disconnected fields individually; every single/bulk metadata write
strips the fields. Live transport state is observable and is the source for
sidebar status, candidate selection, address verification and signing. Startup
and device events no longer persist disconnected state. Metadata, public keys,
live probes, transaction cancellation and signature verification are preserved.

T010 validation (2026-12-03): 165 tests passed across 15 suites, covering
migration/idempotence and concurrent metadata
preservation, single/bulk writes, stale true/false pairing records, live path
selection, sidebar reactivity, native/legacy payments, staking/voting lifecycle,
transport cancellation and submission checks. TypeScript, changed-file
formatting, lint (no errors; existing warnings) and whitespace checks pass.
Physical device confirmation remains pending. Commit requested by the user;
no push requested.

T009 validation: 52 tests passed in the hardware service, native payment,
Trezor reconnect and native approval suites. Diagnostic request counts tolerate
minimal mocked requests. Logs preserve errors before UI normalization and report
witness formats without raw keys, chain codes, signatures or transaction CBOR.

## Validation results (2026-12-02)

- 55 tests passed in six focused suites: repair service, warning/dialog
  integration, wallet API contracts, existing hardware pairing, wallet settings
  and existing connection dialog.
- TypeScript `tsc --noEmit` passed after generating stylesheet declarations.
- Changed-file Prettier, ESLint (zero errors; existing warnings) and stylelint
  passed. `git diff --check` passed.
- `yarn i18n:manage` passed after restoring the pinned FormatJS native binding
  from Yarn's cache. The dev shell's native rebuild had removed that binding.
  New keys have English and Japanese copy; existing unrelated untranslated
  messages are reported by the repository's translation manager.
- No application launch, physical device reconnection, address verification
  or live wallet/config writes were performed during development.
- No commits or pushes. Master's earlier fetch/rename edits are untouched.

### Native Trezor follow-up validation

- 98 tests passed across nine suites: the six repair suites above, native
  Trezor reconnection, existing payments, and main-process hardware service.
- Reconnection tests cover missing/current/stale paths, no live device,
  ambiguity, model mismatch, probe failures, unpairing, replacement and
  disconnection during asynchronous probe/persistence. Account keys are
  preserved without exporting them again.
- TypeScript, changed-file Prettier and diff whitespace checks passed.
  Changed-file ESLint reported zero errors and existing warnings.
- Corrected the Trezor event payload's model type from a device object to the
  string actually emitted by the main process.
- Physical Model T sending still requires manual verification.

### Routine Trezor device event correction

- Updated application logs show getFeatures succeeds during both send attempts
  (19:34:11 and 19:34:53 UTC), with routine device-changed events replacing
  in-memory payloads. Object-reference guards incorrectly reject those updates.
- Replaced those guards with device/account field checks and connection
  generations, preserving rejection of actual disconnect/reconnect cycles.
- Regression coverage now invokes the real device event handler and reloads
  serialized pairing objects, including a subsequent send after binding the
  physical device ID. Also covers changed account keys and mismatched IDs.
- 103 tests passed across nine focused suites. TypeScript, formatting and
  whitespace checks passed; lint has no errors. Physical verification pending.

## Review tasks

- [x] R008 Allow replacement Trezors, prefer remembered identity among multiple devices, and cover recovery after a rejected wrong-device signature in HardwareWalletsStore.trezorReconnect.spec.ts.
- [x] R009 Refresh the saved device ID after account-key export and cover re-pairing in HardwareWalletsStore.pairing.spec.ts.
- [x] R010 Guard malformed pairing records during connection events and wallet lookups, with regression coverage.
- [x] R011 Fix Select label forwarding and cover option closing after a real DOM click.
- [x] R012 Remove environment-specific guide text, clarify the Darwin networking comment, and update the PR description.
- [x] R013 Run focused hardware regressions, TypeScript, lint and formatting.

- [x] R001 Guard malformed metadata and connectivity; allow repair of records without a usable device.
- [x] R002 Refresh Trezor model from the live device while preserving identity/account checks and ambiguity rejection.
- [x] R003 Treat a persisted repair as success independently of later refreshes.
- [x] R004 Use logger-only diagnostics and guard missing device IDs without deleting pairings.
- [x] R005 Align request/query/error conventions, use the shared Select and clean up test names/types/MobX restoration.
- [x] R006 Remove local worktree narration and reword the two reviewed commit bodies.
- [x] R007 Run focused regressions, TypeScript, lint, i18n and formatting; update the review checklist.

### Review validation

- Focused hardware service, storage, API, dialog, reconnect, payment and sidebar
  Jest suites pass, including malformed records, live-model refresh, successful
  persistence despite a refresh failure and missing-ID cleanup.
- TypeScript, changed-file ESLint, stylelint, stable translation regeneration
  and treefmt pass. ESLint reports existing warnings.
- Physical-device verification remains in the quickstart checklist.

### Follow-up review validation (2026-12-04)

- 197 tests passed across 13 suites: 151 hardware service, storage, API, repair,
  pairing, reconnect, payment, submission and sidebar tests, plus 46 send,
  staking and voting container tests.
- TypeScript, changed-file treefmt and whitespace checks pass. Changed-file
  ESLint reports zero errors and existing warnings.
- New regressions cover replacement Trezor IDs across missing/current/stale
  paths, saved-ID preference among multiple devices, ambiguous replacements,
  retry after a wrong-device signature, account-key-export ID refresh,
  malformed records in device events/lookups and Select option closing after
  native DOM label activation.
- Physical replacement-device and wrong-device retry checks remain manual.
