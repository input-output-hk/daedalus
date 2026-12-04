# Implementation Plan: macOS release processing on Linux

**Branch**: `001-macos-local-release` | **Date**: 2026-11-06
**Spec**: [spec.md](spec.md) | **Base**: `master` at `8d961fa48`

## Summary

Expose macOS application/product archives as new Hydra outputs. Extend DRT's
fetch/sign flow to consume them, sign code with the `apple-codesign` Rust library,
build flat installer packages in Rust, sign the outer archive, notarize and staple
locally on Linux. Retain macOS for compilation and independent acceptance tests.
Darwin cross-compilation is a possible subsequent feature and is excluded here.

## Technical Context

| Concern | Choice |
|---|---|
| Implementation | Existing Rust 2021 `release-cli` (DRT); Nix output changes |
| Development | `nix develop .#release-cli`; pinned Cargo lock and Crane build |
| Producer platforms | Existing `aarch64-darwin`, `x86_64-darwin` |
| Release platform | Existing `x86_64-linux`; no new host platform in this feature |
| Signing/notary | `apple-codesign` library, evaluated at documented 0.29.0 API |
| Package writing | Evaluate Rust writers/primitives; selection gated by macOS proof |
| Transport | Deterministic tar.gz archive plus separately hashed JSON manifest |
| State | Local versioned JSON checkpoints and isolated workspaces |
| Performance | Stream archives/payloads; do not hold the whole app in memory |
| Validation | Rust contract/failure tests; Darwin package/install/signature acceptance |

No project constitution existed. The initialized
[constitution](../../.specify/memory/constitution.md) records current agreements.
No new application stack, service, SDK or general agent automation is introduced.

## Constitution Check

- Specification and tasks precede implementation: satisfied by this artifact set.
- Existing wallet/product/release boundaries retained: required by FR-008/009/013.
- Nix/Rust and worktree rules: use this verified sibling, pinned dependencies and
  the existing DRT shell. No `/nix/store` enumeration.
- Affected-boundary evidence: native macOS acceptance gates below are mandatory.
- Credentials/publication: no secrets in derivations and no live signing or
  publication authorized by planning. No automatic commits or external issues.
- Post-design review: no known exception. SDK-free packaging feasibility and Pilot
  seal behavior remain validation gates; do not label them already implemented.

## Current Source and Intended Changes

| Existing file | Change |
|---|---|
| `flake/lib/builders/darwin.nix` | Export completed per-cluster app payload before installer/signing; retain native build |
| `perSystem/darwin.nix` | Expose payload/archive/manifest outputs |
| `perSystem/pilot-darwin.nix` | Export full product layout and reproducible signing/materialization inputs |
| `flake.nix` | Add Hydra payload job family for both architectures/products |
| `release-cli/src/fetch.rs` | Fetch/verify intermediate payloads from selected evaluation |
| `release-cli/src/cli.rs`, `main.rs` | Route explicit local macOS backend; retain other platforms |
| `release-cli/src/sign.rs` | Integrate local backend while retaining legacy operation during rollout |
| `release-cli/src/installers.rs` | Distinguish inputs, attempts and final installable artifacts |
| `release-cli/src/macos/` (new) | Manifest/extraction, signing, pkg writer, notary and checkpoint adapters |
| `release-cli/tests/` | Contract, failure/recovery, archive and release-discovery coverage |
| `perSystem/release-cli.nix` | Dependencies and lightweight checks; native acceptance where appropriate |
| `.agent/ops/macos-local-release.md` (new) | Operator setup, migration, validation and recovery |

Use these as intended integration points, not a requirement to split every
operation into a separate module. Keep unrelated publisher work intact when
integrating with the active release-tooling branches.

## Phase 0 — Prove the Difficult Boundaries

Runtime configuration uses `APPLE_TEAM_ID`, `APPLE_CODESIGN_P12`/`APPLE_CODESIGN`
for the Application identity/path and password, and `APPLE_SIGN_P12`/`APPLE_SIGN`
for the Installer identity/path and password. Explicit probe path/team options
override defaults; the optional password-file option overrides the password
environment variable. Never serialize passwords.

## Direct Nix integration amendment (2026-12-04)

The operator requested direct Nix acquisition, no required Hydra fetch, and no
remote signing. Use feature 006's locked revision/NAR hash as the input authority.
For the local macOS implementation, obtain the existing unsigned native PKG
through Nix as a packaging template. Preserve its Distribution, PackageInfo,
scripts, minimum OS and identifiers; extract Payload without executing scripts,
sign application code, regenerate Payload/Bom and size metadata, then sign the
outer package using the corrected Rust signer. This avoids a parallel producer
recipe/transport pipeline for the current release. Archive-producer tasks below
are superseded where the trusted Nix package already supplies those inputs.

Implement bounded path/link-safe streaming cpio extraction and emission in Rust.
Use pinned Nix bomutils for Bom generation and libarchive for XAR assembly, with
explicit root ownership and preserved symlinks/modes/empty directories. These are
open-source Linux packaging tools, not Apple's SDK or native packaging commands.
Inspect their output independently in tests; macOS acceptance remains mandatory.
Keep Pilot gated until its shared-content/native seal proof is demonstrated.

Use apple-codesign's library Notarizer/Stapler, with a local atomic attempt state
binding input/output hashes and public signing identities. Persist upload intent
before submission and the submission ID immediately on return. An interrupted
upload with no ID is an explicit ambiguity, never an automatic resubmission.
Resume known IDs, require Accepted, retain rejection logs, retry ticket retrieval
without resubmission and verify the final package before normal GPG signing.
Use APPLE_NOTARY_KEY_FILE for the library's JSON API-key configuration; it remains
outside Git/Nix/state. Live tests and native reports are operator-run, without
agent access to daedalus-signing or SSH to the Mac.

Native evidence is collected by the operator, without agent SSH access. Add
`drt macos validate-package --input … --sha256 … --output …` to run Apple's
package signature, Gatekeeper and stapled-ticket checks on a private copy bound
to the expected digest. Preserve command results in JSON even on rejection.
An explicit `--install` opts into installation on `/`; require installed app
paths and verify their nested signatures after successful installation. Report
OS/architecture and separate automated checks from unperformed launch, offline,
upgrade, ownership and Pilot sharing acceptance. Never call this full acceptance.

1. Capture a known-good native package's expanded metadata and installed behavior
   for both a standalone cluster and Pilot. Record identifiers, version fields,
   install ownership, relocation, scripts, product requirements and profile paths.
   `installers/data/plist` currently names old OS versions: inspect the effective
   native output and supported matrix rather than silently changing policy or
   treating those strings as proof that Electron supports them.
2. Pin and inspect `apple-codesign` source and transitive dependencies in the Nix
   environment. Validate bundle/scoped settings, timestamps, installer signing,
   notary submission/status/log access and stapling. Document license/MSRV/build
   implications and actual API use. Public docs alone do not prove DRT integration.
3. Evaluate `embala-pkg`/XAR/cpio/BOM primitives against the required package shape.
   `apple-flat-package` is not a turnkey writer. Check streaming, directory and
   symlink handling, scripts, install metadata and explicit ownership. Do not adopt
   a writer simply because a minimal CLI-only package installs.
4. Build a synthetic Electron-shaped app with nested code on macOS; sign/package
   on Linux; expand, inspect and install on macOS. Progress to an actual Daedalus
   payload only after the basic library/writer contract is established.
5. Prove Pilot separately: materialize app views in a signing workspace, sign shared
   executable/framework content under consistent settings, sign profile-owned
   helpers and seal each full app view. Export a compact package layout which
   reconstructs exactly those signed views without rewriting code or resources.
   Check for signer inode replacement and diverging shared-file settings. Preserve
   the installed layout and sharing; do not resolve a failure by copying Electron
   per profile or weakening verification. The exact signing order/compact layout
   mapping is settled by this proof and recorded in `research.md` before rollout.

Gate: demonstrate macOS-valid standalone and Pilot artifacts, or explain the
failure and ask before implementing a different approach. No hidden SSH or native
packaging fallback is part of the new backend. Remote DRT signing is removed.

## Phase 1 — Archive and Hydra Contract (US1)

Implement [contracts/artifacts.md](contracts/artifacts.md). Archive already bundled
release files, not a raw Nix output containing store-only dependencies. Export
each standalone cluster and Pilot as distinct products with the canonical source,
version and configuration selection. Keep binaries/native resources intact.

Publish `macosPayload.<system>.<product>` jobs and matching package attributes
`macos-payload-<product>` with archive + manifest build products. Keep existing
installer jobs during migration. Fetch only the exact selected job/product pair;
verify manifest and archive SHA-256 from trusted Hydra metadata. Never substitute
the newest successful build or a binary-cache package with a different identity.

Keep fetched payloads under an intermediate directory excluded from
`InstallerDir`/release discovery. Missing hashes and duplicate candidates are
errors. Verify metadata before opening credentials. Extraction is confined and
does not follow symlink ancestors or execute supplied scripts/code.

## Phase 2 — Local Signing and Package Assembly (US2)

Use the `apple-codesign` library directly behind a DRT adapter. Keep secrets in
runtime configuration by path/provider reference, never in Nix interpolations or
checkpoint serialization. Configure app certificate/key, installer certificate/key,
and team notary API credentials separately; validate identity/team consistency.

Use a reviewed signing-policy mapping for main app, helpers, frameworks, native
addons and backends. Preserve justified existing entitlements without blindly
applying Electron's JIT permissions to every backend. Use timestamps and hardened
runtime where required. No executable/layout fixup may occur after final sealing.

Build `Bom`, `Payload`, `Scripts`, `PackageInfo`, and any `Distribution`/resources
needed to match the effective current product. Retain package identifiers and
receipts; normalize ownership intentionally. Use the proven Pilot compact-layout
mapping. Sign the completed package using the Installer identity.

Keep archive/package construction and code signing in DRT; do not shell out to
`codesign`, `productsign`, `pkgbuild`, `productbuild`, Keychain or `xcrun` in the
Linux path. Native tools are independent validators on test Macs.

## Phase 3 — Notarization, Recovery and Finalization (US3)

Persist state through downloaded → verified → app-signed → pkg-built → pkg-signed
→ submitted → accepted → stapled → finalized. Only finalized artifacts enter the
normal release set. Persist a checkpoint atomically after validating each output.

Bind state to input digest, product, architecture, source, package recipe/policy
digest, relevant certificate identity and stage-output digest. Lock per attempt;
write outputs to temporary paths and atomically promote completed files. A
checkpoint is not a trust root: rehash stage outputs and invalidate descendants
when inputs/policy/identity change.

Save the submission ID immediately after response. Resume polling accepted or
in-progress known submissions. If the response was lost, reconcile through
available submission history/log identity before re-uploading; if ambiguous,
report the ambiguity and require an explicit retry. Do not promise exactly-once
remote submission across an unknowable network boundary.

Notary rejection is terminal for those submitted bytes. Timeouts leave resumable
state, not success. Retry transient ticket availability separately from submission.
Staple, verify the result, then calculate final hashes/GPG signatures. Reuse existing
release upload/newsfeed behavior for final `.pkg` names and platform keys.

## Validation and Rollout

Automated Linux checks cover archive fidelity/confinement, missing/mixed Hydra
metadata, package structure/ownership, signing-policy classification, notary
rejection/timeout/recovery, altered checkpoints and exclusion of intermediate
files. Use mock services for ordinary CI; no production credentials in Hydra.

Native macOS evidence records exact revision/hash, architecture, macOS release,
certificate identity, notarization ID and tool output. Validate with `codesign`,
`pkgutil`, `lsbom`, `stapler`, `spctl` as applicable and real Installer/Finder
behavior; an accepted notarization is not sufficient. Test normal Gatekeeper
quarantine handling and offline ticket use. Exercise Mainnet and all Pilot app
views after postinstall on Intel and Apple Silicon; cover alternate volumes,
supported upgrade/reinstall, state preservation and prototype refusal behavior.

Establish old/new equivalence on the same CI payload before claiming local macOS
release readiness. The operator explicitly removed all remote DRT signing during
feature 006; report missing local stages rather than invoking a fallback. Update
release docs and flag help together.

For implementation, run DRT tests, clippy with denied warnings, Rust formatting,
relevant Nix checks and treefmt through the project shell. Required application
checks apply if implementation changes application code. Plan-only validation is
link/contract/coverage review and `git diff --check`, not execution evidence.

## Design Review

During implementation, the operator requested a one-time shell export helper for
the existing Mac identities. `release-cli/scripts/export-macos-identities.sh`
prompts for old/new passwords and uses embedded native Swift/Security APIs for
selective export, avoiding unrelated System keychain identities. It leaves key
ACLs unchanged; native export authorization remains an operator prerequisite.
This helper is outside the Linux DRT runtime and does not change the Rust release
backend design.

Spec, plan and tasks have been checked for requirement coverage and scope
consistency. No production implementation or native acceptance has been performed.
The only unresolved implementation selections are the validated Rust writer and
Pilot signing/materialization details, both scheduled before dependent work.
