# Tasks: macOS releases from Linux

**Status**: Phase 0 in progress. Experimental DRT inspection/signing probes and
synthetic library tests exist. Native signed-reference RSA verification exposed a
library mismatch; the targeted RSA verification/signing correction now verifies
the reference's RSA and CMS signatures. Production/native acceptance remains gated.
**Spec**: [spec.md](spec.md) | **Plan**: [plan.md](plan.md)

Live integration validation runs on the operator's host with provisioned
credentials/artifacts. Publication remains a separate operator action. No
automatic commit or push is implied.

## Phase 0 — Compatibility proofs

The 2026-12-04 direct-Nix amendment in plan.md supersedes the separate Hydra
archive producer/fetch tasks for this release. Native compatibility gates remain.

- [ ] T031 Implement safe streaming native-package template extraction/reassembly,
  signing identities and standalone app/package signing; validate links, ownership,
  scripts/Distribution preservation, size metadata and synthetic signed fixtures.
- [ ] T032 Implement digest-bound notary intent/ID/resume/rejection/stapling state
  with failure-injection tests and wire into feature 006's direct sign command.
- [ ] T033 Run Rust/Nix checks, update operator credential/validation commands, and
  prepare exact-artifact native acceptance evidence for the operator's ARM Mac.

- [x] T030 Add operator-run native validation in `release-cli/src/macos/native.rs`, CLI help and an operations guide; bind results to a required package SHA-256, retain failed checks, gate explicit installation on successful checks, and test orchestration without macOS or privilege escalation. Supports T003–T005/T026; does not replace their native evidence.

T030 validation: 67 Rust tests pass, one pre-existing privileged test is ignored;
Clippy with warnings denied, targeted treefmt, and `nix build .#drt --no-link`
pass. The `aarch64-darwin` DRT derivation evaluates. Native execution/build on
macOS remains operator-run; no SSH access or signing credential access was used.

- [ ] T001 Capture the current standalone and Pilot package/installed baselines from `flake/lib/builders/darwin.nix`, `perSystem/pilot-darwin.nix`, and native outputs; record receipts, ownership, requirements, scripts, links, relocation and supported lifecycle in `research.md`.
- [x] T002 Inspect/pin `apple-codesign` and candidate package-writer sources through the available external-source workflow; record licenses, MSRV, actual library APIs and Nix/dependency implications in `research.md`; propose `release-cli/Cargo.toml`/lock changes.
- [ ] T003 Prove Rust package writing and library signing on a synthetic Electron-shaped fixture with links, nested bundles, scripts and explicit ownership; add fixtures/tests under `release-cli/tests/` and validate with native Apple tools.
- [ ] T004 Prove actual standalone Daedalus signing, assembly and installation from Linux; record native signature, Installer, Gatekeeper and startup results for the exact artifact in `research.md`.
- [ ] T005 Prove Pilot shared-code signing order, profile seals, compact-package reconstruction and installed hardlink/signature behavior using `packaging/darwin/` fixtures and `perSystem/pilot-darwin.nix`; record the selected mapping in `research.md` and the artifact contract.

Dependencies: T002 follows T001; T003 follows T001–T002; T004 follows T003;
T005 follows T003 and the Pilot baseline. T004–T005 are feasibility gates before
finalizing production package/signing implementation. Explain failures and ask
before implementing a different approach; do not substitute a silent fallback.

## Phase 1 — US1: Export and fetch CI payloads

- [ ] T006 [US1] Lock the v1 archive/manifest/recipe/signing-policy schemas in `contracts/artifacts.md` using T001/T005 findings; add validation types in `release-cli/src/macos/`.
- [ ] T007 [US1] Export full per-cluster app archives/manifests in `flake/lib/builders/darwin.nix` and `perSystem/darwin.nix`; add producer fidelity and no-store-reference checks.
- [ ] T008 [US1] Export Pilot's complete compact layout, scripts, policy and manifest in `perSystem/pilot-darwin.nix`; preserve current prototype status and shared-payload representation.
- [ ] T009 [US1] Publish `macosPayload.<system>.<product>` jobs for both existing Darwin systems in `flake.nix`, retaining existing installer outputs during migration.
- [ ] T010 [US1] Extend `release-cli/src/fetch.rs`, `cli.rs` and metadata models to select payload jobs explicitly, require both hashes and record exact evaluation/build/product/source identity; isolate intermediates from installer discovery.
- [ ] T011 [US1] Implement bounded, link-safe extraction and full manifest validation in `release-cli/src/macos/`; never execute imported scripts/binaries locally.
- [ ] T012 [US1] Add producer/fetch/extraction tests in `release-cli/tests/` and Nix checks covering both architectures, hyphenated products, archive fidelity, traversal/escaping links, bad hashes, duplicates, mixed identities and missing metadata.

Dependencies: T006 follows T001/T005. T007/T008 follow T006; T009 follows both.
T010 follows T006/T009; T011 follows T006/T010. T012 completes the US1 acceptance
slice. Native export builds may run without release secrets.

## Phase 2 — US2: Sign and package locally

- [ ] T013 [US2] Add credential-provider configuration and identity/expiry/team preflight in `release-cli/src/macos/` and `cli.rs`; keep secrets out of logs, state and Nix inputs.
- [ ] T014 [US2] Integrate `apple-codesign` library APIs in `release-cli/src/macos/` for reviewed per-path app/helper/framework/addon/backend signing with required timestamps and entitlements.
- [ ] T015 [US2] Implement the proven Pilot materialization/sealing/compact-export mapping in `release-cli/src/macos/`, preserving exact signed bytes and existing `packaging/darwin/` postinstall behavior.
- [ ] T016 [US2] Implement flat `.pkg` generation using the validated Rust writer/primitives, including BOM, cpio payload/scripts, ownership, PackageInfo and product Distribution/resources as required; preserve current identities and relocation rules.
- [ ] T017 [US2] Sign final packages with the Installer certificate in `release-cli/src/macos/`; route `sign --macos-backend local` through `sign.rs`/`main.rs` without invoking an SSH build or Apple tool.
- [ ] T018 [US2] Add integration tests for nested-code coverage, signature settings, Pilot shared-file consistency, package metadata/scripts/links, wrong credentials, immutable signed payloads and execution without macOS binaries in `PATH`.

Dependencies: T013 follows T002/T006/T011. T014 follows T004/T013; T015 follows
T005/T014. T016 follows T003–T005/T011/T014/T015; T017 follows T013/T016.
T018 follows T014–T017. Do not change app/runtime behavior to bypass a package gate.

## Phase 3 — US3: Notarize, resume and finalize

- [ ] T019 [US3] Implement locked, atomic, versioned attempt state in `release-cli/src/macos/`, binding inputs/policy/identities and output hashes to stage checkpoints.
- [ ] T020 [US3] Integrate library notary submission/poll/log APIs, recording submission IDs promptly and resuming known submissions; handle rejection, timeouts and ambiguous upload outcomes explicitly.
- [ ] T021 [US3] Integrate ticket retrieval/stapling and final verification, preserving submitted and final package digests; retry ticket propagation without resubmitting accepted bytes.
- [ ] T022 [US3] Connect finalization to existing hashing/GPG/release discovery in `release-cli/src/main.rs`, `installers.rs` and release code; exclude intermediate files and preserve final filename/newsfeed contracts.
- [ ] T023 [US3] Add failure-injection/mock-service tests for every stage boundary, post-acceptance interruption, ticket delay, credential redaction, output mutation, concurrent attempts and missing/invalid checkpoints.
- [ ] T024 [US3] Add mixed-platform/legacy-directory regression tests confirming Windows/Linux paths and explicit legacy macOS selection remain usable, and that no new-path failure silently invokes remote signing.

Dependencies: T019 follows T006/T010 and is integrated while implementing local
stages. T020 follows T013/T017/T019; T021 follows T020; T022 follows T021;
T023 covers T019–T022; T024 follows T022. Release readiness is gated on accepted,
stapled final bytes rather than the presence of an unsigned companion.

## Phase 4 — Acceptance and migration

- [ ] T025 Run Rust tests/clippy/format and relevant Nix output checks through `nix develop .#release-cli`; update `perSystem/release-cli.nix` for dependencies/fixtures and run treefmt; record results and investigate failures under the working agreement.
- [ ] T026 Validate final standalone Mainnet and Pilot packages on supported Intel and Apple Silicon macOS hosts: native signatures, Gatekeeper/quarantine/offline tickets, actual install/launch/backends, all Pilot profiles, sharing, alternate volumes and current upgrade/refusal behavior; cover naming/configuration for every exported cluster.
- [ ] T027 Verify a complete selected-Hydra-evaluation → local Linux DRT → final manifest dry run, with zero release secrets on the builder and no remote release operations; compare old/new install behavior and final hashes without publishing.
- [ ] T028 Write `.agent/ops/macos-local-release.md` and update `.agent/workflows/build.md`/CLI help with credential setup, input selection, stage recovery, legacy selection and finalization order; mark cross-compilation as an out-of-scope potential follow-up.
- [ ] T029 Enable the reviewed local macOS backend after T025–T028 evidence. Remote DRT signing was removed at the operator's request in feature 006; preserve the new local Windows path and unrelated artifacts.

Dependencies: T025 follows implementation/test tasks; T026 follows T018/T021/T025;
T027 follows T022–T026; T028 follows the validated interface and recovery behavior;
T029 follows T025–T028. Native acceptance/live Apple service evidence is not
replaced by mocks or specification review.

## Requirement Coverage

| Requirements | Tasks |
|---|---|
| FR-001–FR-004 | T006–T012 |
| FR-005 | T011–T012 |
| FR-006–FR-009 | T001–T005, T014–T018, T026 |
| FR-010 | T013, T018, T023, T027 |
| FR-011 | T019–T021, T023 |
| FR-012 | T021–T023, T027 |
| FR-013 | T010, T022, T024, T027 |
| FR-014 | T024, T026–T029 |

T002's source/API/dependency work is complete. T001 and T003 have partial evidence
in `research.md`; their native installation, package-writer and signature acceptance
criteria are incomplete, so their boxes remain unchecked. This does not satisfy
the T004/T005 native feasibility gates. T013/T014 have experimental
identity/signing code only. This
task graph does not authorize
subagents; tasks are ordered for dependency clarity.
