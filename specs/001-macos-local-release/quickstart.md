# Planned Operator Flow

This is a design walkthrough, not an implemented runbook. Current DRT does not
yet offer the proposed local backend or macOS payload selectors.

Experimental `drt macos inspect-package`, `drt macos sign-probe`, and the
operator-run `drt macos validate-package` native evidence command are now
implemented for Phase 0. See the [operator runbook](../../.agent/ops/macos-local-release.md)
for commands and the signed-reference verification issue. They do not implement
the intended production sequence below.

## Prerequisites

- Native Darwin Hydra builds for the selected source and product, with new
  archive/manifest build products for both existing architectures.
- DRT built through the repository Nix environment on `x86_64-linux`.
- Local Developer ID Application and Installer certificates/private keys, plus
  App Store Connect team key credentials. Do not put them in the repository,
  flake arguments, Nix store, logs or CI build environment.
- Sufficient local disk for fetched inputs, signing views and staged installer.
- Network access for trusted Hydra downloads, timestamps, notarization uploads,
  status/log queries and ticket retrieval.

## Intended sequence

1. Select the exact Hydra evaluation and product. DRT fetches Darwin payloads
   through the proposed `fetch-installers --macos-input app` selector and existing
   non-Darwin installers when requested.
2. DRT verifies both files' hashes, metadata and complete extracted contents.
   Review source/product/version/architecture before using signing credentials.
3. Select `sign --macos-backend local`. DRT preflights local identities, signs
   nested code and bundles, builds and signs the package, submits it and saves
   submission metadata. No application build or remote signing call occurs.
4. DRT waits or resumes polling, staples an accepted ticket, verifies the output
   and generates final hashes/GPG signatures. Rejected, incomplete or unstapled
   new-path artifacts do not enter the normal release set.
5. Validate the exact final package on matching macOS. Use the normal existing
   DRT release/newsfeed process only after acceptance and operator authorization.

## Recovery expectations

- Download failure: resume/refetch against the recorded hash; never use a partial
  archive or the latest different Hydra build as a substitute.
- Signing/package failure: keep original inputs; retry from the last valid
  checkpoint after resolving the reported cause.
- Notary timeout: reuse the recorded submission ID; do not blindly upload again.
- Lost submit response: reconcile available server history; if ambiguous, DRT
  reports that and requires an explicit retry decision.
- Accepted but ticket unavailable: retry stapling without rebuilding/re-signing.
- Changed input/policy/output: invalidate affected checkpoints and descendants.
- Need the old path: select it explicitly with appropriate old inputs; the local
  backend never silently sends credentials or work to an SSH signing host.

## Developer entry point

Use `nix develop .#release-cli` in this worktree. Read `spec.md`, `plan.md`,
`contracts/artifacts.md` and `tasks.md` before implementation. Start with the
package/library and Pilot compatibility proofs. Cross-compilation remains a
separate potential follow-up after this release boundary works.
