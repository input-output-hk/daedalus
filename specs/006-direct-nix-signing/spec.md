# Direct local release signing

Implement in the operator-selected `001-macos-local-release` worktree for this
release. Number 006 follows existing/allocated 001–005; no new branch is needed.

## Operator outcome

`drt sign DIR --version GITREV_OR_TAG --env CLUSTER` creates DIR when absent,
resolves the selected Daedalus source once, obtains Linux/Windows outputs through
Nix and both Darwin unsigned PKGs from Hydra by exact revision, and performs
signing. No preceding fetch command or pre-existing installer is required.
Existing skip switches remain.

## Requirements

- Require an explicit Daedalus git revision or tag; record its resolved commit,
  NAR hash, selected source and actual package version in release metadata.
  Before builds/signing, prove the resolved commit is reachable from an
  advertised upstream branch or tag. Archive availability does not establish
  this: GitHub also serves fork-only commits under the upstream archive URL.
- Use one pinned source for all local and remote Nix operations. Never select a
  different source implicitly or edit a fetched release's provenance to bypass
  a mismatch. Require --env for a new directory; reuse recorded env when present.
- Linux: obtain .bin/.deb/.rpm/.pkg.tar.zst via nix build and copy exact outputs.
- Windows: run the selected source's local-token builder directly, signing all
  bundled PE files and final NSIS installer. No unsigned EXE download or SSH.
- macOS: feature 001 signs the enclosed app and rebuilt PKG, notarizes/staples
  locally, and retains verified signed/stapled existing packages. Keep native
  acceptance operator-run and Pilot gated on its shared-code seal proof. No SSH fallback.
- Discover the exact full revision in the Daedalus Hydra project's evaluation
  history, including PR jobsets and pagination. No matching evaluation is an
  error. For either Darwin architecture, wait with visible CI status while its
  installer job is unfinished; fail on a failed build or missing job/product.
  Require a successful exact-system/environment job, matching artifact filename,
  and mandatory Hydra SHA-256 before local signing. Never substitute another
  revision or fall back to a Darwin Nix build. Preserve existing artifacts on
  discovery/download/signing failures. Keep downloads staged until verified.
  Bound each platform acquisition by DRT_HYDRA_WAIT_SECONDS (default six hours,
  allowed 1–86400 seconds), with bounded metadata and download retries.
- Retain verified unsigned Darwin PKGs in the local XDG cache across signing
  attempts and release directories. Key entries by full revision, Hydra SHA-256
  and product filename; rehash on every reuse. Redownload corrupt entries, and
  publish cache files atomically only after verification. Serialize concurrent
  acquisition of the same entry and never modify cached bytes while signing.
- --skip-code-sign obtains missing unsigned installers through the same platform acquisition paths
  and retains existing matching artifacts and detached signatures without
  signing credentials. fetch-installers refuses differing existing bytes;
  use a new download directory to avoid replacing potentially signed installers.
  Platform skip switches
  suppress obtaining and signing those platform outputs. Add --skip-linux.
- Reject mixed-source/environment directories. On reruns verify existing Windows
  and macOS signatures; keep signed files, replace unsigned/invalid files after
  staged signing succeeds. Never infer success from an unsigned companion or
  stale checkpoint. A failed HSM operation stops without automatic retry.
  Pilot code signing fails before any HSM operation. Windows signature
  description/URL are runtime configuration; sign-stream stdout is binary-only.
- Keep secrets out of Nix inputs/state/logs; never modify HSM PINs. No publication,
  tagging or push is authorized. Local commits are explicitly requested.
  Preserve fetch-installers as an optional
  download command, without requiring it for sign.

## Acceptance

December 14 review follow-up: run the DRT test suite as a named Hydra check;
validate Apple identities and notary authentication before acquiring or building
any installers when a selected macOS target needs signing. Verified existing
macOS packages and unsigned-only runs must not require Apple credentials. Keep
the ops banner and operator paths consistent with this workflow. Explicitly
document the MSVC servicing/toolset selection and rebuilt wallet outputs.
Master releases require a Hydra jobset evaluating upstream master. Document a
post-merge check for automatic jobset creation and exact merge-revision evaluation.

Mock Nix and signing boundaries to prove new-directory operation, tag resolution,
exact source selection, all Linux formats, Windows inner/outer signer routing,
platform skips, unsigned mode, existing-source mismatch, changed signed output,
resume, and failure preservation. Run Rust tests/clippy, targeted formatting and
packaged Nix checks. Native/live signing acceptance remains separately recorded.
Hydra mocks must cover both architectures, PR/paginated discovery, absent eval,
queued-to-complete CI polling, failed builds, missing/wrong products, digest
mismatch, exact source/name matching, skips and preservation on failures.
