# Tasks

- [x] T001 Create and verify the sibling worktree; specify ordered concurrency,
  coordinated output, error handling and the GPG confirmation gate.
- [x] T002 Add coordinated progress/tracing/subprocess diagnostics with safe
  standalone and binary-stream behavior.
- [x] T003 Run Windows, both macOS architectures and Linux concurrently; share
  preflight and Hydra state, join/report every worker and gate GPG on success.
- [x] T004 Add the interactive GPG checkpoint and unattended override.
- [x] T005 Add barrier-based concurrency/failure/progress/prompt regressions;
  update operator docs and run packaged Nix tests/Clippy/format/docs checks.
- [x] T006 Commit the tested implementation and record remaining native checks.

## Validation

- Packaged DRT and the named Linux test/Clippy checks: 123 tests pass, one
  existing privileged test ignored; Clippy denies warnings.
- Repository treefmt and documentation checks pass (97 documentation files).
- Both Darwin test derivations evaluate; native execution was not performed.
- Fixtures prove four-worker overlap, one shared Hydra lookup, join-before-GPG,
  failure retention, checkpoint behavior and concurrent verbose pipe draining.
- Live Windows HSM signing and simultaneous ARM/Intel signing, notarization,
  stapling and installation remain operator acceptance checks. No real secrets,
  Apple submissions or HSM operations were used for these regressions.
