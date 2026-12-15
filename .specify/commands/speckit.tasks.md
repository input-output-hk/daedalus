---
description: Derive dependency-aware Daedalus implementation tasks from a reviewed plan.
argument-hint: Optional task scope or constraints
---

## User input

$ARGUMENTS

## Instructions

1. Read `AGENTS.md`, `.specify/memory/constitution.md` and
   `.specify/workflows/speckit.md`. Run
   `.specify/scripts/bash/check-prerequisites.sh --json`, inspect the selected
   paths and read `spec.md`, `plan.md` and relevant research/contracts.
2. Use `.specify/templates/tasks-template.md`. Reuse completed tasks and reviewed
   graphs. On native adoption, map legacy task IDs, states, dependencies and
   outstanding evidence; record the handoff and a single execution owner.
3. Write `tasks.md` with unique IDs, actual target paths, explicit dependencies
   and story mapping: `- [ ] T001 [US1] Action in exact/path`. Organize foundation,
   independently verifiable user stories, integration/validation and handoff.
   `[P]` is only for truly independent work; it does not authorize spawning agents.
4. Include acceptance/evidence tasks for affected IPC/API/process/storage,
   failure/cancellation/recovery, UI/themes/accessibility, packaging and platform
   boundaries. Required project tests are mandatory; avoid tests that merely
   mirror a low-impact implementation. Distinguish mocks from physical evidence.
5. Include English message/catalog work and a separate human translator handoff
   when copy changes. Agents leave Japanese as `!!!English text`; keep translation
   pending until human copy is supplied. Do not mark catalog checks as translation.
6. Include minimum local checks: JS/TS compile, Jest and lint; `yarn i18n:manage`
   for changed messages; Rust formatting, `cargo test` and Clippy for affected
   crates; affected stylelint/Cucumber/Storybook/integration/platform checks.
   Hydra `required` remains the CI gate. Keep unresolved constitution exceptions,
   human governance translation dependencies and manual release gates explicit.
7. Review requirement-to-task coverage, ordering, independent story acceptance,
   scoped changes and evidence ownership. Report counts, dependencies and unresolved
   decisions. Stop at tasks; do not start implementation without authorization.

Preserve append-only history. No automatic commits or external publication.
Report failed checks and unresolved gates without weakening them.
