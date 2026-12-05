# Daedalus Spec Kit Constitution

## Purpose

This records existing project and user working agreements for Spec Kit. It
does not replace `AGENTS.md`, `.agent/` documentation, or current user instructions.
The portable scaffolding was initialized from the installed Codex Spec Kit skill
(snapshot 0.4.2); there was no existing `.specify` installation in this checkout.

## Principles

### I. Specify before implementing

New features require a specification, implementation plan, and actionable tasks.
Honor a request to stop at planning. Reuse existing artifacts; do not recreate
completed stages or treat task parallelism as authorization to spawn agents.

### II. Preserve wallet and release identities

Retain product/profile boundaries, wallet data, backend selection, and existing
security controls. Release changes must identify their input artifacts and
preserve the final manifest and update-channel contracts unless explicitly
specified otherwise. Never commit credentials or private keys.

### III. Use the established toolchain

Use Nix development environments and pinned dependencies. Maintain release
automation in the existing Rust DRT application. Investigate this checkout
directly and use the agentic-nix skill for unavailable external source. Never
enumerate or crawl `/nix/store`.

### IV. Validate at the affected boundary

Use meaningful tests for changed behavior and integration contracts. Real macOS
installation and Gatekeeper evidence is required when a release change affects
those boundaries; parsing an archive does not establish installation success.
Run required project checks through Nix. If an approach or test fails, report
the failure and ask before implementing a different approach.

### V. Keep work isolated and reviewable

Use the established sibling-worktree layout, verify absolute paths immediately,
and inspect branches, worktrees, existing specs and known abandoned numbers
before allocating a numbered feature. Preserve unrelated user changes. Run
treefmt and the required checks before any requested commit. Planning does not
authorize publication, production signing, notarization submissions or uploads.

## Workflow

Use the installed `$speckit` skill from Codex. Feature artifacts live in `specs/`;
link them from `.agent/plans/` so the established documentation index can find
them. Do not migrate unrelated historical plans. Project-specific Rust checks
use `nix develop .#release-cli`; application changes also require the applicable
TypeScript/Jest checks documented in `.agent/workflows/`.

## Governance

Current explicit instructions take precedence. Amend this record when the
underlying agreements change; do not introduce additional approval gates by
interpretation. This initial record is a transcription of existing constraints,
not a claim of separate user ratification.

**Version**: 1.0.0 | **Initialized**: 2026-11-06
