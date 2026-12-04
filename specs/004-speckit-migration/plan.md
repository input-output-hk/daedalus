# Implementation Plan: Spec Kit migration

**Branch**: `004-speckit-migration` | **Date**: 2026-12-04
**Spec**: [spec.md](spec.md)

## Summary

Use the installed portable Spec Kit snapshot (0.4.2). Move supporting `.agent/`
directories to `.specify/` at the same depth, and `.agent/plans/` to
`specs/legacy/` at the same depth. This preserves most relative navigation.
Remap rooted paths and cross-tree relative links mechanically, excluding
append-only historical sections. Record an inventory with original hashes.
Keep original feature names, task graphs and execution states.

## Technical context

- Documentation: Markdown, JSON task graphs, existing Bash helpers and assets.
- Application: existing TypeScript/Electron/React/MobX and Rust architecture.
- Storage: tracked local files; no service or database migration.
- Platforms: documentation is platform-neutral; build filters cover all packages.
- Toolchain: project Nix shell; no new dependency or maintained migration tool.
- Source inspection: current checkout and selected imported memory records.

## Constitution check

Before migration: preserve full-node, signing, mTLS, IPC and release boundaries;
do not change application behavior. Preserve all wallet data and unrelated files.
Specify/plan/tasks precede implementation. No translation is generated. No
publication, signing or commit is implied. Only project-relevant, publishable
agreements enter the constitution.

After migration: verify template gates, human-translation instructions,
protected history, packaging filters and real helper paths. Record actual
validation without treating scaffolding or prior feature evidence as new proof.

| Gate | Before design | After design | Reason / evidence |
|---|---|---|---|
| I: Scope, decisions, stages, dependencies | Pass | Pass | Spec and tasks precede migration; imported graphs retain their execution state. |
| II: English, human Japanese ownership, markers | Pass | Pass | No product copy changes; constitution, i18n playbook and templates enforce ownership. |
| III–IV: Custody, IPC/remote authority, mTLS | Not applicable | Not applicable | Documentation and source exclusions do not change these runtime boundaries. Their invariants are preserved in the constitution. |
| V: State, cancellation, process ownership | Not applicable | Not applicable | No wallet, chain, network or process lifecycle mutation. |
| VI, IX: Nix, tooling, pins, packages | Pass | Pass | Project shell; no dependency changes. New paths are excluded from application source and packages. |
| VII–VIII: Relevant boundary evidence | Pass | Pass | Documentation/integrity/native helper checks plus packaging filters, compile and Jest; exact results and limits belong in validation.md. No GUI/device/installer claim. |
| X–XI: Worktree, external actions, history | Pass | Pass | Verified sibling path; no publication; all 71 protected sections match Git originals. The original index is preserved separately following the user's explicit confirmation. |

## Structure and compatibility

```text
.specify/
  memory/constitution.md
  readme.md
  system/ SOPs/ ops/ findings/ skills/ workflows/
  scripts/bash/ templates/ init-options.json
  commands/speckit.*.md          # project prompts exposed by .claude symlink
  migration-map.json
specs/
  README.md
  legacy/                       # all imported planning workspaces
  004-speckit-migration/         # native spec, plan, tasks and validation
```

Active instructions are replaced with Spec Kit routing. Old root-relative paths
inside protected history are interpreted through the migration map; this is
documented, rather than altering append-only records. Existing generic legacy
planning instructions become historical reference, with active routing to native
templates. Source filters retain old exclusions for compatibility and add both
new trees. The documentation checker excludes `specs/legacy/` as it previously
excluded `.agent/plans/`; native specs remain checked. Generic templates are
scaffolding, not actual dependency/version claims.

## Validation

The command-entrypoint follow-up adds nine project-authored prompts rather than
importing another project's command bundle. Each prompt must consume arguments,
read the local constitution, use existing helpers and templates for its stage,
honor stage boundaries and avoid automatic publication. Validate command names,
frontmatter and `.claude/commands` symlink resolution without executing feature
creation, implementation or external issue submission.

Compare all original/destination paths, assets and protected logs against Git
base content. Compare local-link resolution before and after migration; repair
only relocation regressions. Run the existing documentation checker, Bash
syntax checks, native prerequisites and project formatting through Nix.
Run TypeScript compile and Jest for touched JavaScript integration files, plus
focused checks that the new trees are excluded from source/package inputs.
Do not build installers for a path-filter-only change if equivalent source
filter evidence establishes the boundary. Report a failed approach/check and
ask before implementing a different approach, per the working agreement.

## Rollback and dependencies

Changes remain local and reviewable. Reverting the migration restores original
paths; no wallet state or release artifacts are touched. Related sibling specs
001–003 remain on their branches and are not copied or renumbered. Merging this
work later requires reconciling their overlapping `.specify`/AGENTS changes.
