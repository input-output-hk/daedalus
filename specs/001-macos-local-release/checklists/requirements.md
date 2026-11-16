# Specification Quality Checklist

**Feature**: [macOS releases from Linux](../spec.md)
**Reviewed**: 2026-11-06

- [x] Outcome distinguishes native macOS compilation from Linux release processing.
- [x] Darwin cross-compilation is explicitly a possible follow-up outside scope.
- [x] Existing Intel/Apple Silicon targets and initial Linux release host are named.
- [x] Standalone clusters and Pilot's complete shared layout are covered.
- [x] Unsigned payloads are distinct from final installers and published updates.
- [x] Stories include priorities, independent tests and Given/When/Then scenarios.
- [x] Requirements and success criteria have stable identifiers and task coverage.
- [x] Source/product/hash consistency and archive filesystem fidelity are specified.
- [x] Extraction and imported-code handling have explicit boundaries.
- [x] App signing precedes packaging; Installer signing is distinct from app signing.
- [x] Native metadata/lifecycle compatibility and Pilot signing are feasibility gates.
- [x] Secrets stay local and outside artifacts, state, logs and Nix build inputs.
- [x] Notary recovery distinguishes known submissions from ambiguous network outcomes.
- [x] Final hashes/signatures follow stapling; mutation invalidates readiness.
- [x] Legacy and other-platform behavior have migration/regression coverage.
- [x] Native macOS acceptance is distinct from mock/structural checks.
- [x] Unproven library/writer capabilities are recorded as gates, not accomplishments.
- [x] Plan-only delivery leaves all implementation tasks unchecked.

## Review Result

No unresolved product-scope question blocks implementation planning. Package-writer
suitability and the exact Pilot signing/materialization mapping must be proven in
T001–T005 before dependent implementation. This checklist reviews requirement
quality; it is not evidence that artifacts were built, signed or installed.
