# Tasks: local macOS signing

- [x] R004 Normalize new signature-directory/file modes independently of umask;
  preserve original payload modes and verify archive round trips.

December 14 validation: the restrictive-mode archive regression passes in the
named Nix `drt-test` check; new signature paths are 0755/0644 and original 0555/0600
payload modes survive rebuilding. Apple preflight is shared across architectures
and occurs before Linux/Windows builds or Hydra downloads when signing is needed.

- [x] R001 Apply the package entitlements to Electron Frontend and the backend
  executables as well as nested Electron apps; verify signing scopes.
- [x] R002 Persist Apple's submission ID before S3 upload and provide explicit,
  digest-bound recovery after a failed upload, with failure-injection coverage.
- [x] R003 Keep credential examples outside the checkout; update operator checks.

Review validation (2026-12-12): packaged DRT passes 115 tests; one existing
privileged test is ignored. Denied-warning Clippy, treefmt and ShellCheck pass.
Signed synthetic Intel/ARM executables retain JIT entitlements. Both notary
authentication modes checkpoint the public ID before the shared S3 uploader;
mock failures prove checkpoint ordering and explicit digest-bound retry.
Actual Intel/Apple silicon launch with node/wallet running remains operator-run.

Earlier Hydra-export/backend-mode tasks were superseded by the operator's direct
Nix/no-remote-signing instructions. Both Darwin unsigned inputs now come from
revision-matched Hydra evaluations (feature 006). Current plan: [plan.md](plan.md).

- [x] T002 Inspect and pin signing/XAR APIs; retain source/license/native-reference research.
- [x] T030 Build operator-run native validation without agent SSH or credential access.
- [x] T031 Implement bounded template/payload handling, standalone app and outer
  package signing, BOM/XAR regeneration and metadata preservation. Exercise both
  architectures with synthetic nested apps and independently decoded archives.
- [x] T032 Implement digest-bound notary intent/ID/resume/rejection/stapling state
  with failure-injection tests; connect it to direct Nix `drt sign`.
- [x] T033 Complete packaged Nix checks, denied-warning Clippy, formatting and
  operator instructions; commit a branch ready for the operator's full test.
- [ ] T034 Operator: sign an actual release using the local HSM and Apple identities,
  notarize/staple, then collect native Windows and macOS acceptance evidence.
- [x] T035 Support the operator's existing APPLE_NOTARY_USER/PASS through Apple's
  app-specific-password token exchange; test HTTP credential boundaries,
  submission/status/log handling and token reuse; update checks/docs and commit.
- [x] T036 Fix native PackageKit Scripts extraction failure by storing cpio
  members without extra XAR compression; test raw member bytes, reject old outputs,
  and validate the correction with native Installer fixtures.
- [x] T037 Seal generated nested CodeResources in resource-directory source
  templates by signing the isolated extraction in place; regression-test the
  outer manifest and record native codesign findings.
- [ ] T005 Follow-up: prove Pilot shared-code/profile seals and native hardlink
  reconstruction before enabling Pilot local signing.

Native debugging was explicitly authorized on 2026-12-05. Inert Installer fixture
tests reproduced the extra-XAR-compression failure and passed after correction.
Diagnostic repacking of the real release enabled native full expansion. Its app
failed deep/strict codesign due to an added source-template CodeResources file;
removing that file only in the diagnostic copy passed native codesign. The
production fix seals the generated file by signing the isolated extraction in
place. Final freshly signed/notarized package acceptance and Gatekeeper remain
unperformed; the old app assessment was rejected. No wallet access, app launch or
replacement of the existing installed Daedalus app occurred. Synthetic tickets
and self-signed test identities never represent Apple trust or live notarization.

Validation: 99 Rust tests pass, one existing privileged test is ignored. The
packaged Nix build and packaged denied-warning Clippy pass; targeted treefmt and
whitespace checks pass. Documentation checks pass over 94 files.
The ARM Darwin DRT derivation evaluates; the DRT native validation command
still needs testing on the freshly generated release. Commits are requested and recorded; no push/tag/publication,
live Apple submission, PIN change or private signing-checkout access occurred.
