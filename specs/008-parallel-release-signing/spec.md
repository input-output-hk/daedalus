# Parallel release signing

Branch: `008-parallel-release-signing`, based on master after PR #3511.
This is next-release work; keep the wrapping-up release worktree unchanged.

## Outcome

`drt sign` starts independent background workers in priority order: Windows,
macOS ARM and Intel, then Linux. A macOS architecture waiting for notarization
must not block signing or acquisition for another architecture or OS. Only after
all workers succeed, including both selected macOS notarization/stapling flows,
may detached GPG signing begin. Pause for Enter before the GPG password prompt.

## Requirements

- Preserve one source-resolution/reachability check, directory lock, early Apple
  preflight, exact-source acquisitions, signed-output retention and atomic output
  publication. One Windows worker serializes all HSM operations; never retry a
  failed PIN operation or alter a PIN.
- Start Windows first, then both macOS architectures, then Linux. Workers run
  concurrently; Linux formats can remain sequential within their worker.
- Share one revision-matched Hydra evaluation and one preflighted Apple context.
  Each architecture keeps separate staging and notarization checkpoints. Wait
  for already-started workers on failure, retain successful results and resumable
  Apple state, report failures promptly, and never enter GPG if any worker fails.
- Workers send progress and diagnostics through a channel. One coordinator writes
  complete messages to stdout, including acquisition, signing, notarization and
  stapling completion. Raw subprocess/library logs cannot interleave directly;
  verbose logs use the same coordinator. Binary signing-stream stdout stays binary.
- After joining workers, drain progress before prompting. If GPG signatures are
  needed, require an interactive Enter confirmation; `--no-gpg-pause` explicitly
  permits unattended signing. `--skip-gpg` and verification-only reruns do not
  pause. Before Apple preflight or workers, reject noninteractive runs with
  missing selected installers, missing GPG sidecars or selected code that needs
  signing. Retain the final terminal check in case worker output changes bytes
  and invalidates an existing sidecar. No vault access or password storage is added.
- Preserve existing CLI skips, cache verification, progress quiet/verbose policy,
  metadata provenance, and failure-safe installer/GPG sidecar publication.

## Acceptance

Use offline barrier-based fixtures to prove overlapping OS work and both Darwin
flows, start priority, single Hydra discovery, prompt/GPG ordering, no GPG after
any failure, successful-worker preservation, complete output messages and binary
stream isolation. Exercise missing Apple credentials before workers. Run packaged
DRT tests, Clippy, treefmt and docs through Nix. No live HSM/Apple/native acceptance,
push, tag or publication is authorized by this implementation task.
