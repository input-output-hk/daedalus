# Implementation plan

Reuse the existing DRT Rust/Nix stack and signing adapters. Add a direct source
orchestration module; keep CLI parsing and command dispatch small. Resolve a
GitHub Daedalus revision/tag with nix flake metadata, retain the immutable locked
URL for all builds, and read version from the exact resolved source package.json.
Use argv-based subprocess calls; never interpolate credentials into Nix.
Print a stage message before source resolution and each acquisition/signing
operation. Full Nix diagnostics (including eval warnings) and Windows assembly
logs stream only with --verbose; otherwise capture them and report on failure.
Normal output shows phase/status updates. macOS acquisition reports Hydra
lookup/wait/download/hash status.
Retain Nix JSON and the final Windows artifact path for
internal parsing.

Prepare and lock the release directory before mutation. Compare existing metadata
against resolved source/version/environment. Write metadata atomically. Recheck
signatures on existing artifacts on each invocation; no completion-state file or
unsigned-companion heuristic is needed. Replace an existing unsigned CI file
only after a signed candidate is complete; remove its stale GPG signature.

Refactor Windows assembly to accept a fully selected flake attribute and output
directory, so it no longer needs a downloaded installer filename. Remove legacy
remote signing and --skip-upload entirely. Connect macOS to feature 001's local
app/package signing and resumable notarization/stapling. Stage output before
publication into the installer directory. Keep local Windows operations serial
and retain the capability check for the explicitly selected source's builder.
Collect Linux and unsigned Windows outputs from exact nix build --json output paths,
reading only the exact output's hydra-build-products manifest and declared file.

For both Darwin architectures replace Nix acquisition with revision-based Hydra
discovery in the existing fetch module. Reuse its evaluation/build models and
streaming SHA-256 downloader. Scan the Daedalus project's jobsets and paginated
evals, select the newest exact full revision, and retain one eval per invocation.
Poll only requested unfinished jobs every 30 seconds, reporting waiting for CI;
finished failure or missing installer/product is an error. Download only one safe
PKG filename for the exact architecture/environment and require its SHA-256.
Validate filename version/revision/environment before signing. Resolve metadata
and entitlements from the selected source as before. No Darwin Nix/SSH fallback.
Use DRT_HYDRA_URL to select a Hydra server (default https://ci.iog.io); keep
requests scoped to that server, with request timeouts and bounded discovery.

Cache verified unsigned Darwin products under $XDG_CACHE_HOME/drt/hydra (fallback
$HOME/.cache/drt/hydra), partitioned by full revision, SHA-256 and filename. Keep
per-entry filesystem locks across lookup/download/publication, rehash hits, and
atomically replace corrupt entries after successful download verification. Copy
from the cache to private signing staging; signing and failed attempts must not
alter or discard the reusable unsigned input. Consult current Hydra metadata
before reuse so absence/failure/provenance checks retain their existing behavior.

Use existing release metadata fields where possible, with optional source fields
for backwards-readable JSON. Never treat mock coverage as native acceptance.
The new interface supersedes the proposed Windows-only source override in 005.

For the December 14 review, share package-test fixtures and native tools with a
new crane cargoTest check, automatically collected by hydraJobs.checks and its
required/nonrequired aggregates. Prepare and reuse one Apple signing context
before the platform acquisition loop, only if an enabled macOS target is not
already release-ready. Cover missing credentials before Linux/Windows builds
or Hydra traffic. Refresh the operator banner, remove personal paths and the
ineffective MSVC --major argument alongside --manifest, and document the actual
MSVC and wallet derivation changes. Record the external master-jobset prerequisite.
