# Tasks

- [x] T001 Specify direct Nix signing and source/provenance/resume contract.
- [x] T002 Require --version, add --env/--skip-linux, and implement source resolution,
  directory creation/locking, metadata checks and atomic metadata.
- [x] T003 Refactor Windows for direct output assembly, remove remote signing,
  and preserve unsigned Linux/Nix acquisition and GPG handling.
- [x] T004 Update boundary tests for skips, all formats, mismatch, resume and failure.
- [x] T005 Run Rust, formatting and packaged Nix checks; document exact operator commands.
- [x] T006 Report source resolution, acquisition, signing and notarization stages;
  stream Nix diagnostics and Windows assembly progress without buffering until exit.

Validation: 90 Rust tests pass, one existing privileged test is ignored. The
packaged Nix build passes, including its Rust tests. Clippy with denied warnings
and targeted treefmt pass. Feature 001's local macOS assembly, signing and
notarization/stapling are integrated for operator testing. Native/live acceptance
remains unperformed. Local commits were explicitly requested; no live release
signing, SSH connection, private signing-checkout access, push, tag or publication
was performed in this completion pass.
