# Tasks: local macOS signing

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
- [ ] T005 Follow-up: prove Pilot shared-code/profile seals and native hardlink
  reconstruction before enabling Pilot local signing.

Native acceptance remains unperformed by the agent. Synthetic tickets and
self-signed test identities never represent Apple trust or live notarization.

Validation: 90 Rust tests pass, one existing privileged test is ignored. The
packaged Nix build and packaged denied-warning Clippy pass; targeted treefmt and
whitespace checks pass. Documentation checks pass over 94 files.
The ARM Darwin DRT derivation evaluates; native execution
remains operator-run. Commits are requested and recorded; no push/tag/publication,
live Apple submission, PIN change or private signing-checkout access occurred.
