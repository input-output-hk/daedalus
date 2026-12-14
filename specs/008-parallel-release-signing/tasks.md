# Tasks

- [x] T001 Create and verify the sibling worktree; specify ordered concurrency,
  coordinated output, error handling and the GPG confirmation gate.
- [ ] T002 Add coordinated progress/tracing/subprocess diagnostics with safe
  standalone and binary-stream behavior.
- [ ] T003 Run Windows, both macOS architectures and Linux concurrently; share
  preflight and Hydra state, join/report every worker and gate GPG on success.
- [ ] T004 Add the interactive GPG checkpoint and unattended override.
- [ ] T005 Add barrier-based concurrency/failure/progress/prompt regressions;
  update operator docs and run packaged Nix tests/Clippy/format/docs checks.
- [ ] T006 Commit the tested implementation and record remaining native checks.
