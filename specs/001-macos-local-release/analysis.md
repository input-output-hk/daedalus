# Consistency review: operator-test branch

**Date**: 2026-12-04

The direct-Nix/no-remote-signing instruction supersedes the original Hydra
archive-export and explicit backend-mode design. Spec, plan, contracts, quickstart
and tasks now describe the implemented standalone pipeline. Research retains the
original feasibility findings rather than presenting them as native acceptance.

| Requirements | Implementation and validation | Tasks |
|---|---|---|
| FR-001/002 | Native PKG template, bounded streaming cpio/XAR, links/modes/ownership/checksums; independent decoders and inventory tests | T031 |
| FR-003/004 | Runtime identity role/team/chain/expiry/key checks; nested app/Mach-O signing; synthetic Intel/ARM crypto tests; Apple ID/password authentication adapter and HTTP credential-boundary tests | T031/T035 |
| FR-005 | Payload/Bom/size regeneration, preserved scripts/Distribution, native RSA correction and independent signature tests | T031 |
| FR-006/007/008 | Bound atomic attempt/notary state, intent before upload, known-ID resume, ambiguous-ID reconciliation, rejection logs and delayed-ticket tests | T032 |
| FR-009/010 | Staged final output, excluded intermediates, signature checks before replacement, existing metadata/GPG contract and failure-preservation tests | T032/T033 |
| Native acceptance | Operator-run exact-digest Mac validation plus Windows/native installation and launch checks | T034, unperformed |
| Pilot | Shared-code and profile seal proof required before enablement | T005, deferred |

Remaining limitations are explicit: real Apple/HSM end-to-end acceptance has not
been performed in this session; no native Mac build/execution is implied by
Darwin derivation evaluation. Full native package/install/Gatekeeper acceptance
requires operator evidence. The branch is prepared for that first full test,
not automatic publication. Commits are authorized; pushes and tags are not.
