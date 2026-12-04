# Tasks: Spec Kit migration

- [x] T001 [US1] Inspect project context, memories, worktrees and allocated numbers.
- [x] T002 [US3] Create and verify sibling worktree; bootstrap portable `.specify`.
- [x] T003 [US3] Write `spec.md`, `plan.md` and this execution checklist.
- [x] T004 [US2] Define `.specify/memory/constitution.md` and source provenance.
- [x] T005 [US1] Inventory and relocate context and all planning artifacts; repair
  navigation while preserving assets, task states and append-only history.
- [x] T006 [US3] Replace entrypoints and planning instructions; customize templates.
- [x] T007 [US2] Correct i18n playbook and frontend guidance for human translation.
- [x] T008 [US1] Update packaging, Nix filters, formatting and documentation checks.
- [x] T009 [US1] Validate complete inventory, protected history and relocation links.
- [x] T010 [US3] Run native helpers, documentation, shell, formatting, TypeScript and
  Jest checks; record evidence and unresolved limitations in `validation.md`.
- [x] T011 [US2] Review constitution/template/workflow consistency and complete
  `checklists/requirements.md`; leave work ready for review without publication.
- [x] T012 [US3] Add nine `.specify/commands/speckit.*.md` command prompts exposed
  through `.claude/commands/`; update entrypoint documentation and validate names,
  stage instructions, constitution gates, symlink resolution and active docs.
- [x] T013 [US1] Exclude only the vendored `.specify/scripts/bash/` snapshot from
  `tests/shellcheck.nix`; verify the full Nix ShellCheck derivation and retain
  coverage for project-owned scripts, helper syntax and native prerequisites.

Dependencies: T004 informs T006–T007. T005 precedes path updates in T006–T008.
T009–T010 follow those changes; T011 follows validation.

## Review follow-up — 2026-12-14

- [x] T014 Restore master's helper lint fixes and ShellCheck coverage; replace
  prefix-based feature selection with exact names and explicit selection on any
  branch. Verify collision, missing-name and invalid-path fixtures.
- [x] T015 Reconcile constitution, commands, templates and i18n/frontend guidance
  with all review requests, retaining personal settings outside project policy.
- [x] T016 Repair assistant symlinks and command discovery; remove automatic
  agent-context updates; update portable migration summary and PR description.
- [x] T017 Run focused helper, documentation, formatting and full Nix ShellCheck
  checks; append current results without rewriting historical evidence.

T017 follows T014–T016. Review source: PR #3508, review 6341378760.

## Approval follow-up — 2026-12-15

- [x] T018 Record ratification and reconcile authorization, fallback, changelog,
  gate and specification wording for review 6344106710.
- [x] T019 Guard implicit plan creation; verify missing master/feature paths
  remain absent and another feature's plan remains unchanged.
- [x] T020 Run documentation, formatting, helper and full ShellCheck checks;
  append current publication and verification evidence. Depends on T018–T019.
