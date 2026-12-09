# Feature: macOS releases signed locally from Linux

**Branch**: `001-macos-local-release`
**Status**: Local standalone pipeline implemented for operator acceptance testing.

## Outcome

The operator runs `drt sign DIR --version GITREV_OR_TAG --env CLUSTER` once for
Windows and macOS. Feature 006 resolves one source and obtains unsigned native
PKGs from matching Hydra evaluations, with CI waiting and SHA-256 verification.
This replaces the original separate Hydra payload
export design. DRT signs application code, rebuilds/signs the installer, notarizes
and staples locally on Linux. No SSH signing or Mac packaging round-trip remains.
CI compilation still uses native Darwin builders; cross-compilation is out
of scope. Existing ad-hoc/upstream signatures may be replaced by release signatures.

Support both existing Darwin architectures and standalone installer clusters.
Keep Pilot explicitly gated pending shared-code/profile seal acceptance evidence;
do not change its installed sharing/layout or sign incomplete profile shells.
Windows signing is specified in feature 005. Publishing, release tags and runtime
wallet/application changes are outside this feature.

## Requirements

- **FR-001** Use the exact source's native unsigned PKG as the Installer metadata/scripts
  template. Preserve identifiers, receipts, destinations, scripts, minimum OS,
  modes, symlinks, hardlinks and empty directories. Never execute imported code.
- **FR-002** Bound extraction and reject paths/links escaping the workspace, collisions,
  special files, corrupt checksums and unsupported ownership/payload formats.
- **FR-003** Check Application/Installer certificate roles, team, validity, Apple chain and
  key matching. Credentials remain runtime-only, outside Git/Nix/checkpoints/logs.
- **FR-004** Sign nested Mach-O code and app bundles using Rust libraries, timestamps and
  hardened runtime. Give Electron apps their selected source's entitlement policy.
- **FR-005** Rebuild Payload, Bom and size/count metadata from the signed tree. Sign the
  final XAR with the Installer identity, then verify signatures and payload hashes.
- **FR-006** Persist source/input/policy/certificate/output bindings and atomic checkpoints.
  Retain the completed signed package for notarization retries.
- **FR-007** Persist upload intent before contacting Apple and record the public
  submission ID before S3 upload, for both authentication modes. A known-ID,
  incomplete upload may be explicitly resubmitted with APPLE_NOTARY_RETRY_UPLOAD=1
  only for unchanged signed bytes; retain previous IDs without credentials.
  An ambiguous no-ID upload requires explicit reconciliation against Apple's log
  and the exact submitted SHA-256; never automatically resubmit it.
- **FR-008** Resume known submissions. Retain rejection logs, refuse rejected outputs and
  retry delayed ticket lookup without another upload. Track submitted/final hashes.
- **FR-009** Publish only completed signed/Accepted/stapled candidates into the release
  directory; keep intermediates excluded from normal installer discovery.
- **FR-010** Preserve final filenames, existing meta.json/GPG/newsfeed/release contracts.
  Keep verified signed/stapled existing packages; replace unsigned ones only after
  a new candidate succeeds. Preserve existing artifacts when any stage fails.

## Acceptance

Automated tests exercise both architectures with synthetic nested apps, complete
payload/package/signing assembly, independent cpio/XAR/BOM inspection and corrected
RSA/CMS verification. Failure tests cover extraction, mismatched inputs, notary
rejection, timeout, uncertain upload, accepted-ticket delays and altered outputs.
Run packaged Nix checks, denied-warning Clippy and relevant formatting.

The first full operator test uses actual Apple identities and the Windows HSM.
Validate the exact PKGs on matching Macs with native signature, Gatekeeper,
stapler, install/app checks; then check launch/backends, receipt/ownership,
upgrade/refusal and quarantine/offline behavior. Synthetic tests establish branch
readiness for this test; they do not establish native acceptance or authorize
publication. Pilot remains a separate acceptance task.
