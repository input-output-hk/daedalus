# macOS releases from Linux

Canonical Spec Kit artifacts for branch `001-macos-local-release`:

- [Specification](../../../specs/001-macos-local-release/spec.md)
- [Implementation plan](../../../specs/001-macos-local-release/plan.md)
- [Research and decisions](../../../specs/001-macos-local-release/research.md)
- [Artifact contract](../../../specs/001-macos-local-release/contracts/artifacts.md)
- [Tasks](../../../specs/001-macos-local-release/tasks.md)
- [Operator acceptance test](../../../specs/001-macos-local-release/quickstart.md)
- [Requirements checklist](../../../specs/001-macos-local-release/checklists/requirements.md)
- [Consistency review](../../../specs/001-macos-local-release/analysis.md)

Status: standalone app/package signing, native-template assembly, resumable
notarization/stapling and operator-run native validation are implemented for
acceptance testing. Actual native acceptance remains operator-run; Pilot is gated
on its shared-code seal proof. Remote DRT signing has been removed; source selection follows
[direct Nix signing](../../../specs/006-direct-nix-signing/spec.md). Darwin
cross-compilation is a potential follow-up outside this work.
