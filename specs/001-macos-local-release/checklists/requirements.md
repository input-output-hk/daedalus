# Specification quality checklist

**Reviewed**: 2026-12-04 | [spec](../spec.md)

- [x] Distinguishes native compilation, local release processing and native acceptance.
- [x] Uses direct Nix source/PKG acquisition and removes obsolete backend/fetch modes.
- [x] Names both Darwin architectures and standalone scope; explicitly defers Pilot.
- [x] Defines stable requirements, implemented tasks and independent verification.
- [x] Preserves package identities/scripts/lifecycle and archive filesystem semantics.
- [x] Separates Application signing, Installer signing and notarization/stapling.
- [x] Keeps credentials outside Nix/Git/state/logs and never invokes imported code.
- [x] Distinguishes known-submission resume from ambiguous upload reconciliation.
- [x] Requires final-byte verification and atomic replacement of existing artifacts.
- [x] Names native checks that remain operator-run and unproven by synthetic tests.

This checklist reviews requirements. It is not evidence of Apple trust, native
installation, live notarization or publication.
