# Feature Specification: Build macOS in Hydra, release locally from Linux

**Feature Branch**: `001-macos-local-release`
**Created**: 2026-11-06
**Status**: Compatibility probes implemented; production local pipeline incomplete
**Base**: local `master`, `8d961fa48`
**Input**: Expose unsigned macOS applications in Hydra, download them with DRT,
and perform application signing, installer assembly/signing, notarization and
stapling locally on Linux using Rust libraries. Record cross-compilation as a
potential follow-up outside this work.

## Outcome and scope

Hydra's existing macOS builders produce complete application payloads without
Developer ID credentials. DRT consumes the exact artifacts from a selected Hydra
evaluation and completes the macOS release on Linux. The Mac builder does not
receive release secrets, and release processing does not rebuild the application
or send signed payloads back to a Mac for packaging.

"Unsigned" means not signed with the release Developer ID. Existing ad-hoc or
upstream signatures may be present and are replaced where the signing policy
requires. A transport archive is an intermediate build artifact, never a
user-facing installer or software-update URL.

Scope covers the existing `x86_64-darwin` and `aarch64-darwin` artifacts for
clusters in `installer-clusters.cfg`, plus the existing Pilot product. Pilot
includes its shared payload and Preview, Preprod and Mainnet Flight app shells;
exporting a single app is insufficient for that product. Preserve the current
shipping/prototype status and installation restrictions of each product.

### Explicitly out of scope

- **Darwin cross-compilation from Linux is a potential follow-up, outside this
  feature.** Compilation remains on existing macOS Hydra builders. No replacement
  Apple SDK, GHC cross toolchain, Electron/Chromium source build, Linux-on-M4
  enablement, or new build/target architecture is part of this work.
- Redesigning application/runtime behavior, Pilot sharing, wallet data locations,
  supported macOS versions, installation lifecycle, update routing or branding.
- Reworking Windows/Linux signing or repository publication, replacing GPG, or
  introducing a separate release service or a new maintained automation language.
- App Store distribution. This concerns Developer ID distribution of `.pkg` files.

## User Scenarios & Testing

### User Story 1 — Fetch the exact application built by Hydra (Priority: P1)

As a release operator, I select a Hydra evaluation and product, then download
verified macOS payloads without giving the builder my release keys.

**Independent Test**: Build an unsigned payload archive on each existing Darwin
architecture; fetch it on Linux and compare its manifest, file contents and
filesystem semantics with the producer output.

**Acceptance Scenarios**:

1. **Given** successful Darwin jobs in a selected evaluation, **when** DRT fetches
   a selected product, **then** it downloads the archive and records its source
   revision, product, version, architecture, build identity and verified digest.
2. **Given** missing hashes, duplicate products, mixed revisions/architectures or
   incompatible metadata, **when** fetching or preflight runs, **then** DRT stops
   before using release keys and identifies the inconsistency.
3. **Given** a Pilot payload, **when** extracted on Linux, **then** it contains all
   profile shells, helpers, configurations and shared content needed to reproduce
   the current installed layout without another download or build.

### User Story 2 — Produce the macOS release entirely on Linux (Priority: P1)

As a release operator, I turn a verified payload into a signed and notarized
installer using local credentials and Rust release tooling.

**Independent Test**: On Linux with no macOS tools/SDK installed and no SSH signing
host configured, produce a final installer; validate it on the matching Mac.

**Acceptance Scenarios**:

1. **Given** a verified payload and valid credentials, **when** DRT releases it,
   **then** it signs all required nested code and bundles, assembles a `.pkg`,
   signs it with the installer identity, notarizes it and staples the ticket.
2. **Given** a completed artifact, **when** installed on a supported matching Mac,
   **then** native signature checks, Gatekeeper, installation, Finder launch and
   backend startup succeed without security bypasses or on-device signing.
3. **Given** Pilot, **when** installation materializes its shared app views,
   **then** all three profiles retain valid signatures and distinct identities,
   and the large shared payload is not duplicated per profile.
4. **Given** existing package identities and user state, **when** the new installer
   is installed or upgraded through currently supported paths, **then** its
   receipt, destinations, scripts and data-preservation behavior are preserved.

### User Story 3 — Resume and publish the finished artifact (Priority: P2)

As a release operator, I can recover from interrupted release stages without
mistaking a partial artifact for an accepted release.

**Independent Test**: Interrupt each boundary, including after submission and
before stapling; resume using recorded inputs and verify the exact final bytes.

**Acceptance Scenarios**:

1. **Given** an interrupted notarization, **when** DRT resumes unchanged input,
   **then** it queries the recorded submission rather than blindly resubmitting.
2. **Given** rejection, missing credentials, timeout or stapling failure, **when**
   processing ends, **then** the artifact is not marked release-ready and DRT
   reports the stage and available diagnostic log without exposing credentials.
3. **Given** successful stapling, **when** DRT generates release hashes and GPG
   signatures, **then** they describe the final bytes; intermediate archives,
   incomplete packages and state files are excluded from publication.
4. **Given** a changed input, signing policy or output file, **when** resuming,
   **then** DRT invalidates incompatible checkpoints rather than trusting a
   companion filename or a recorded success alone.

## Requirements

- **FR-001**: Hydra MUST expose a versioned archive and manifest for each selected
  macOS product/architecture, with downloadable build-product declarations and
  mandatory integrity metadata. Existing unrelated installer jobs remain usable.
- **FR-002**: Payloads MUST include the complete application/product layout and
  immutable package/signing inputs needed for offline assembly, apart from
  release credentials and network signing/notarization services.
- **FR-003**: Producer and consumer MUST preserve executable modes, relative
  symlinks, required hardlink relationships and resource bytes. Package ownership
  MUST be intentional rather than inherited from the Linux operator's UID/GID.
- **FR-004**: DRT MUST validate archive integrity and consistency against the
  selected trusted Hydra evaluation/build before signing. Unsupported schema
  versions, absent digests and identity mismatches MUST fail explicitly.
- **FR-005**: Archive extraction MUST remain inside an isolated workspace and
  reject traversal, escaping links, conflicting entries and unsupported special
  files. DRT MUST NOT execute application binaries or installer scripts from the
  payload on the Linux release host.
- **FR-006**: App and installer signing, package assembly, notarization and
  stapling MUST run in DRT on Linux without Apple proprietary tools/SDKs, a remote
  signing host or another application build. Use maintained Rust library APIs
  where suitable; dependency selection requires the plan's compatibility proof.
- **FR-007**: App signing MUST apply the approved bundle identifiers, entitlements,
  hardened-runtime settings, timestamps and certificate chain to all required
  code, including Electron helpers/frameworks, native addons and backend tools.
  Installer signing MUST use the distinct Developer ID Installer identity.
- **FR-008**: Package generation MUST preserve reviewed package IDs, versions,
  install locations, product requirements, relocation rules, scripts, resources
  and supported install/upgrade behavior. Preserve the exact signed payload bytes.
- **FR-009**: Pilot's signing/package process MUST produce valid installed app
  views after its existing materialization step without modifying signed content
  at runtime, weakening sharing or adding security bypasses.
- **FR-010**: Secrets MUST stay on the release host, outside Nix store/build
  inputs, Hydra artifacts, checkpoint files and logs. Certificate keys and the
  notary API key MUST be independently configured and missing values MUST fail
  preflight for the production release path.
- **FR-011**: DRT MUST persist resumable stage and submission metadata bound to
  the exact relevant input/output digests, policy and signing identities. Report
  rejection and service failures; do not infer signing success from filenames.
- **FR-012**: DRT MUST finalize hashes, detached signatures and published metadata
  only after successful signing, notarization and stapling. Subsequent mutations
  MUST invalidate readiness and derived metadata.
- **FR-013**: Fetching, scanning and release discovery MUST distinguish intermediate
  payloads from final installers. Existing non-macOS release artifacts and current
  macOS filenames, platform mappings and newsfeed contracts MUST remain compatible.
- **FR-014**: Remote signing is removed at the operator's explicit request.
  Until local native acceptance passes, report incomplete macOS signing instead
  of producing a release or falling back to SSH. Source selection and cache
  acquisition follow feature 006's required revision/tag interface. No implicit
  production upload is part of migration.

### Key entities

- **Unsigned payload**: archive, versioned manifest, source/build identity and hash.
- **Signing policy**: reviewed per-path settings, identities and installer recipe.
- **Release attempt**: immutable input identity, stage outputs, submission ID,
  diagnostic references and readiness state; never secret key material.
- **Final installer**: signed/stapled `.pkg` and its final digests/signatures,
  associated with the existing release product and architecture.

## Edge Cases

- Hyphenated clusters, spaces/non-ASCII app names, Intel versus ARM artifacts,
  pre-existing ad-hoc signatures, framework version symlinks and nested addons.
- Pilot shared inodes rewritten/replaced during signing, per-profile helpers,
  bundle resource seals over materialized views, and alternate install volumes.
- Expired/wrong certificates, mismatched teams, unavailable timestamp service,
  notary rejection, unknown submission status and delayed ticket availability.
- Interrupted download/extraction/package writing, low disk space, concurrent
  attempts for one output and manually altered workspace files.
- Existing unsigned `.pkg` downloads, old DRT metadata, unrelated platform
  artifacts and previously signed outputs present in the same directory.

## Success Criteria

- **SC-001**: Both existing Darwin architectures export and fetch complete,
  hash-verified payloads; CI builders have zero release signing/notary secrets.
- **SC-002**: DRT produces final `.pkg` releases entirely on Linux, with no Apple
  tooling or SSH build/sign/package call during release processing.
- **SC-003**: Matching Intel/Apple Silicon macOS validation passes for standalone
  Mainnet and Pilot, plus configuration/naming coverage for every exported cluster.
  Evidence records exact hashes, revision, macOS versions and architectures.
- **SC-004**: Mainnet install/upgrade and Pilot's currently supported lifecycle
  pass without changing wallet data or relocation/sharing behavior. All Pilot
  app views pass native signature validation after materialization.
- **SC-005**: Failure-injection tests show no incomplete or rejected artifact can
  enter the production release set; unchanged accepted submissions
  resume without duplicate upload. Final published hashes match stapled bytes.
- **SC-006**: Relevant Rust/Nix checks and platform regression tests pass; the
  migration runbook explains credentials, recovery and selecting the legacy path.

## Assumptions and dependencies

The operator already has the required Apple developer access and can provision
Developer ID Application/Installer credentials and an App Store Connect team API
key locally. Live service/certificate use belongs to implementation validation,
not this planning task. Apple service timing is external and has no fixed SLA here.

The supported release host is initially the existing `x86_64-linux` DRT platform.
This feature does not add `aarch64-linux` flake support. Adding that host or Darwin
cross-compilation later can reuse the same artifact and release boundaries.

See [plan.md](plan.md), [research.md](research.md), [tasks.md](tasks.md), and the
[artifact contract](contracts/artifacts.md). Dependency/writer suitability and
Pilot signing behavior are explicit implementation gates, not proven facts.
