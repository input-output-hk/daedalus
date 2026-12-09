# Tasks

- [x] T001 Specify local HSM workflow, PIN restrictions and implementation plan.
- [x] T002 Implement Rust inspection, file signing and binary stream commands.
- [x] T003 Integrate local backend into DRT sign and Windows builder.
- [x] T004 Package runtime tools and optional isolated SafeNet module through Nix.
- [x] T005 Add meaningful failure/stream/builder integration tests.
- [x] T006 Run checks and hardware smoke; record results and operator commands.
- [x] T007 Add and validate the operator flake using the current Daedalus worktree.
- [x] T008 Make local Windows signing the default and sole Windows backend; remove
  the flag and SSH path, update builder/default-routing regressions and docs, and
  rerun Rust checks and the packaged Nix build. Preserve skip switches and PIN rules.
T009's proposed Windows-only flake override is superseded by feature 006's
required revision/tag and direct Nix acquisition. No override was implemented.
