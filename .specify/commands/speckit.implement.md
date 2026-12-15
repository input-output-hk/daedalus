---
description: Implement the selected Daedalus task plan with constitutional gates and evidence.
argument-hint: Optional task IDs, scope or implementation constraints
---

## User input

$ARGUMENTS

## Instructions

1. Read `AGENTS.md`, `.specify/memory/constitution.md` and
   `.specify/workflows/speckit.md`. Run
   `.specify/scripts/bash/check-prerequisites.sh --json --require-tasks --include-tasks`.
   Verify the selected branch/worktree and read spec, plan, tasks, checklists,
   contracts and relevant domain guidance. Preserve unrelated user changes.
2. Review outstanding checklist items and constitutional exceptions. Resolve
   blocking scope/safety decisions before dependent work; do not silently waive
   them. Distinguish requirement-quality checklists from runtime test evidence.
3. Execute only authorized tasks in dependency order, respecting requested task
   IDs and scope. Reuse implemented work; do not regenerate completed stages.
   `[P]` markers do not authorize agents. Agent preferences are configured by
   the maintainer separately from repository policy.
4. Preserve custody, consent, exact IPC/remote authority, mTLS, wallet/network/
   profile state, process ownership and bounded cancellation/recovery. Follow
   existing TypeScript/React/MobX/SCSS/Rust architecture and release contracts.
5. For copy changes, use stable IDs, English text and translator context; update
   catalogs mechanically. Japanese requires a human translator: use
   `!!!English text` pending human copy, replacing stale Japanese after an English
   meaning change. Supplied human text may be inserted verbatim; do not improvise.
6. Preserve pinned dependencies. Run minimum local checks for changed boundaries:
   compile/Jest/lint for JS/TS, `yarn i18n:manage` for message changes, formatting,
   `cargo test` and Clippy for affected Rust crates, plus affected stylelint,
   Cucumber/Storybook/integration/UI/platform checks. Hydra `required` is the CI gate.
   Preserve required physical/device/installed-artifact evidence as separate gates.
7. Update task status after actual completion, cite verification and retain pending
   manual/translation tasks. Update focused docs and append dated history entries;
   never rewrite prior log entries. Record scope deviations and residual risks.
8. Report failed checks and unresolved gates. Do not weaken tests/security or
   hide incomplete acceptance. Follow the maintainer's configured recovery rules.
9. Report changed behavior, actual checks, unverified evidence and remaining tasks.
   No automatic commit, push, review submission, merge, signing or publication.
