# macOS releases from Linux

Canonical Spec Kit artifacts for branch `001-macos-local-release`:

- [Specification](../../../specs/001-macos-local-release/spec.md)
- [Implementation plan](../../../specs/001-macos-local-release/plan.md)
- [Research and decisions](../../../specs/001-macos-local-release/research.md)
- [Artifact contract](../../../specs/001-macos-local-release/contracts/artifacts.md)
- [Tasks](../../../specs/001-macos-local-release/tasks.md)
- [Planned operator flow](../../../specs/001-macos-local-release/quickstart.md)
- [Requirements checklist](../../../specs/001-macos-local-release/checklists/requirements.md)
- [Consistency review](../../../specs/001-macos-local-release/analysis.md)

Status: experimental signing/inspection and operator-run native validation exist.
Production local `.pkg` assembly, notarization and stapling remain incomplete.
Remote DRT signing has been removed; source selection now follows
[direct Nix signing](../../../specs/006-direct-nix-signing/spec.md). Darwin
cross-compilation is a potential follow-up outside this work.
