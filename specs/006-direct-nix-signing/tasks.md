# Tasks

- [x] T001 Specify direct Nix signing and source/provenance/resume contract.
- [x] T002 Require --version, add --env/--skip-linux, and implement source resolution,
  directory creation/locking, metadata checks and atomic metadata.
- [x] T003 Refactor Windows for direct output assembly, remove remote signing,
  and preserve unsigned Linux/Nix acquisition and GPG handling.
- [x] T004 Update boundary tests for skips, all formats, mismatch, resume and failure.
- [x] T005 Run Rust, formatting and packaged Nix checks; document exact operator commands.

Validation: 74 Rust tests pass, one existing privileged test is ignored. The
packaged Nix build passes, including its Rust tests. Clippy with denied warnings
and targeted treefmt pass. No release signing, SSH connection, key access,
publication, commit, push or tag was performed. New local macOS signing remains
incomplete and is explicitly rejected; feature 001's acceptance gates remain.
