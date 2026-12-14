# Tasks

- [x] R004 Add a named DRT cargoTest check to Hydra with the same fixtures/tools
  as package tests; validate its inclusion in the CI aggregates.
- [x] R005 Preflight and reuse Apple credentials before platform acquisition,
  retaining credential-free unsigned/existing-signed runs; add regressions.
- [x] R006 Refresh the banner, portable paths, MSVC/wallet build documentation
  and PR description; document post-merge master Hydra jobset verification.

December 14 follow-up validation: named Linux `drt-test` passes 116 tests (one
existing privileged test ignored), and denied-warning Clippy passes. Both Darwin
test derivations evaluate. Hydra's required aggregate includes the Linux test;
its nonrequired aggregate includes both Darwin tests. Documentation validation
passes over 94 files. Master jobset creation is a post-merge verification step,
not a pre-merge infrastructure change. No native signing, launch, push or release
publication was performed in this review pass.

- [x] R001 Address Adam's review: preserve existing installers in unsigned mode
  and fetch, verify upstream reachability, gate Pilot before signing, configure
  Windows signature metadata, isolate binary stdout, and bound/retry Hydra IO.
- [x] R002 Add regressions and run packaged DRT, Clippy, treefmt and ShellCheck.
- [x] R003 Refresh the PR description to the current scope and validation.

Review validation (2026-12-12): 115 packaged Rust tests pass, one existing
privileged test is ignored. Denied-warning Clippy, treefmt and ShellCheck pass.
Real local Git fixtures distinguish upstream ancestors and annotated tags from
fork-only commits. CLI/HTTP regressions cover retained signed bytes/GPG sidecars,
early Pilot rejection, configurable Authenticode metadata, stderr-only logging,
bounded CI waits and retries. The Darwin DRT wrapper evaluates and parses;
no native launch, live signing/notarization, push, or publication was performed.

- [x] T001 Specify direct Nix signing and source/provenance/resume contract.
- [x] T002 Require --version, add --env/--skip-linux, and implement source resolution,
  directory creation/locking, metadata checks and atomic metadata.
- [x] T003 Refactor Windows for direct output assembly, remove remote signing,
  and preserve unsigned Linux/Nix acquisition and GPG handling.
- [x] T004 Update boundary tests for skips, all formats, mismatch, resume and failure.
- [x] T005 Run Rust, formatting and packaged Nix checks; document exact operator commands.
- [x] T006 Report source resolution, acquisition, signing and notarization stages;
  stream Nix diagnostics and Windows assembly progress without buffering until exit.
- [x] T007 Discover a matching Hydra eval from the full revision and obtain both
  Darwin unsigned PKGs, waiting visibly for unfinished CI jobs and verifying hashes.
- [x] T008 Cover discovery, polling, both architectures and failure preservation;
  update operator docs and run Rust/Nix/format checks before committing.
- [x] T009 Keep full Nix/eval/builder diagnostics behind --verbose; preserve
  default stage updates and diagnostics on failure, with CLI regression coverage.
- [x] T010 Cache verified unsigned Darwin inputs across release directories;
  test reuse, corruption recovery, failed downloads, revision isolation and
  concurrent acquisition; update operator docs and run required checks.

Validation: 96 Rust tests pass, one existing privileged test is ignored. The
packaged Nix build passes, including its Rust tests. Clippy with denied warnings
and targeted treefmt pass. Feature 001's local macOS assembly, signing and
notarization/stapling are integrated for operator testing. Native/live acceptance
remains unperformed. Local commits were explicitly requested; no live release
signing, SSH connection, private signing-checkout access, push, tag or publication
was performed in this completion pass.

Hydra API metadata and the unsigned ARM PKG endpoint were checked against live
CI (master eval 132573, build 15936246). Both-architecture downloads, PR/page
discovery, CI waiting and failure preservation were exercised against local HTTP
fixtures. No live installer signing/notarization or native acceptance was performed.

T009 validation: all 19 signing integration tests, denied-warning Clippy and
targeted treefmt pass. Regression coverage checks quiet successful runs, verbose
diagnostics, phase updates, and eval/build failure diagnostics.

T010 validation: 104 Rust tests pass, with one existing privileged test ignored.
Cache tests cover both architectures, reuse across directories, isolated staged
copies, corruption recovery, failed downloads, revision/hash isolation and
concurrent acquisition. Denied-warning Clippy and targeted formatting pass.
The packaged Nix build and Clippy check pass; documentation validation passes
over 94 files.
