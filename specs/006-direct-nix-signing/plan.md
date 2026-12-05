# Implementation plan

Reuse the existing DRT Rust/Nix stack and signing adapters. Add a direct source
orchestration module; keep CLI parsing and command dispatch small. Resolve a
GitHub Daedalus revision/tag with nix flake metadata, retain the immutable locked
URL for all builds, and read version from the exact resolved source package.json.
Use argv-based subprocess calls; never interpolate credentials into Nix.
Print a stage message before source resolution and each acquisition/signing
operation. Stream Linux Nix stderr and Windows assembly stdout to operator
stderr; macOS acquisition shows stages by default and Nix diagnostics on failure
or live with --verbose. Retain Nix JSON and the final Windows artifact path for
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
Collect Linux and unsigned-mode outputs from exact nix build --json output paths,
reading only the exact output's hydra-build-products manifest and declared file.

Use existing release metadata fields where possible, with optional source fields
for backwards-readable JSON. Never treat mock coverage as native acceptance.
The new interface supersedes the proposed Windows-only source override in 005.
