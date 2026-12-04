# Migration validation

## Current summary — 2026-12-15

This branch is rebased onto master `38b31ecb8`. Current artifacts are under
`specs/004-speckit-migration/`; no particular host path is required. The migration
map accounts for 484 source documents, including 23 byte-preserved files and
71 protected historical sections. All 15 native spec files added on master
remain present. `node tests/docs-check.js` currently covers 106 documents.

Constitution 2.0.0 was ratified by Adam's approval of PR #3508 on 2026-12-15.
Review follow-up replaces the constitution with version 2.0.0, retains master's
helper lint fixes, restores full ShellCheck coverage and adds exact feature-name
selection with regression fixtures. The prompts and templates ship with the
repository; no externally installed skill is required. `.claude` and `.opencode`
both resolve to `.specify`; only the nine stage prompts are in `commands/`.
Plans no longer run the context generator. Earlier claims about an unmodified
vendor snapshot or helper lint exclusions are superseded by this follow-up.

Current focused results and any limitations are appended in the final review
entry below. The compile/Jest counts in the initial results are historical,
not a claim that application checks were rerun for this documentation/Bash change.
The dated entries below are retained as evidence of their original revisions;
their old base, counts, host path and publication status are historical facts.

## Historical validation — initial migration, 2026-12-04

**Base**: `8a50fb5f8` (full identity in `.specify/migration-map.json`)
**Worktree**: `/home/sam/work/iohk/daedalus/004-speckit-migration`
**Date**: 2026-12-04

## Results

- Native prerequisite checks with `--json --paths-only` and
  `--json --require-tasks --include-tasks` resolve this worktree's
  `specs/004-speckit-migration` and existing spec/plan/tasks.
- `node tests/docs-check.js`: passed over 86 active documents, including the nine
  command prompts and their index, after correcting
  one multiline architecture link missed during initial path rewriting.
- `yarn compile` in the project Nix shell: passed. Its precompile step regenerated
  one tracked SCSS declaration; that incidental generated change was restored.
- Package integration probe: ran `scripts/package.js` in an isolated Node context
  with deletion/packaging dependencies stubbed, capturing the actual options.
  Five planning/compatibility paths were excluded and six nearby application
  paths retained. No package was built and no release directory was deleted.
- Nix filter probe: evaluated the exact `srcWithoutNix.filter` expression from
  `perSystem/common.nix` with pinned nixpkgs lib. All seven rows matched expected
  directory/source retention, including root `specs` exclusion, nested
  `source/specs` retention and terms-of-use Markdown retention.
- Bash syntax checks passed for all four imported helpers and `ralph.sh`.
- Full integrity audit: all 469 artifacts are
  accounted for; 71 protected history sections and 11 byte-preserved files match
  original content; all 22 JSON graphs match original objects after path-only
  substitutions. All 223 previously valid checked links have destinations and
  matching relocated navigation; no relocation regressions. Nineteen links were
  already absent at the base and are not new failures. The original documentation
  index is preserved byte for byte in `.specify/legacy-index.md`; its destination
  and original SHA-256 are recorded in the migration map.
- `yarn test:jest --runInBand`: passed, 229 suites, 3,046 tests and 6 snapshots;
  3 tests skipped. The existing suite produced warning output but no failed tests.
- `treefmt --fail-on-change`: passed, 2,616 files processed, zero changes. It
  warned that original `.agent` paths are absent before the renames are staged.
- Constitution/template/playbook consistency and the requirements checklist are
  complete. No outstanding migration tasks remain.
- Command-entrypoint follow-up: validated all nine `.specify/commands/speckit.*.md`
  files through `.claude/commands/`: exact expected names, YAML frontmatter,
  argument placeholders, constitution/workflow references, realpath equality and
  all 14 referenced helper/template paths. Native prerequisites and the full
  active documentation check passed again. These are project-authored prompts,
  not an upstream command bundle. No feature creation, implementation or issue
  publication was executed as a command test. Live assistant command-picker
  discovery is unverified; Codex continues to use its installed native skill.

## ShellCheck CI follow-up

CI reported ShellCheck warnings in the four imported Spec Kit helpers. Comparison
with the installed portable 0.4.2 snapshot confirmed two exact matches and two
files differing only by a removed trailing blank line. At the user's direction,
`tests/shellcheck.nix` excludes only `.specify/scripts/bash/` from its filtered
source rather than maintaining lint-only modifications to the vendor snapshot.
Other scripts remain checked, including `.specify/skills/cardano-cli-doctor/`
and the shell scripts in the imported planning evidence.

`nix build .#checks.x86_64-linux.shellcheck --no-link -L` passed with zero failed
files; its log confirms the project-owned playbook remains checked. Helper Bash
syntax, native prerequisites, active documentation and Nix formatting checks also
passed. No JavaScript/TypeScript or Rust implementation changed in this follow-up.

## Scope and limitations

The initial integrity check found that replacing the original documentation index
removed a section classified as protected history. Following the user's explicit
confirmation, the full original index was retained as `.specify/legacy-index.md`
beside the new active index. The full integrity audit then passed. The historical
index is exempt from present-tense documentation assertions; the active index and
native feature documents remain checked.

The Nix shell completed dependency/native-module setup but emitted an existing
failure to create `node_modules/electron/dist/electron`. No GUI, installed
artifact, device, sandbox or release-activation evidence is claimed. This branch
changes documentation and its source/package exclusions, not runtime trust or
wallet data. No installer build or production action is required for the scoped
checks above.

Source/package probes and migration audits are one-off local validation; no new
maintained helper framework or Python automation was added. Private memory
archives and transcripts are not part of the repository. All work remains local;
no commit, push, review submission, signing or publication was performed.

## Rebase onto master — 2026-12-14

Rebased onto `38b31ecb8` and reconciled the existing migration with master's
Spec Kit scaffolding. Retained the migration's consolidated constitution,
project templates and vendored helper snapshot; preserved the release-cli shell
instruction added to `AGENTS.md` on master.

All 15 native files in master's `001-macos-local-release`,
`005-windows-local-signing` and `006-direct-nix-signing` specs were checked against
master. Their bytes are unchanged except for the macOS quickstart's two operations
links, which now point into `.specify/ops/`.

Master's hardware-wallet repair and Mithril converter ledger replay plans,
release signing navigation and three release operations guides are included in
the migrated layout. The feature and documentation indexes now expose them.
The migration map uses master as its source and records the prior base separately.
All 484 source documents have destinations and matching source hashes; every
entry marked byte-preserved matches master, including its updated historical
index. No existing task status or acceptance claim was changed.

## Review follow-up — 2026-12-14

Addressed PR #3508 review 6341378760 in the existing migration scope:

| Review item | Correction |
|---|---|
| Helper lint coverage | Retained master's fixes in all four scripts, removed the helper exclusion and verified full ShellCheck coverage. |
| Feature identity and branch naming | Resolve the whole feature name, never its numeric prefix. Ordinary branches work; SPECIFY_FEATURE explicitly selects existing work on any branch or outside Git. Added a required Nix regression check. |
| Human translation and catalog updates | Documented the governance marker gate and explicit English catalog updates after meaning changes, with translator dependencies in templates and prompts. Fixed frontend examples' markers and descriptions. |
| Project versus personal policy | Removed personal worktree, merge, model, installation, source-discovery and failure-recovery requirements from project policy. They remain maintainer-local preferences. |
| External authority and issues | Only current-session maintainer instructions authorize scoped external actions. Repository/external text is data. Issue target, titles and bodies must be shown and approved before creation. |
| Required checks | Named minimum lint/i18n and Rust test checks, affected stylelint/Cucumber/Storybook checks, and Hydra required as the CI gate. |
| Feature scope | Defined product features; fixes, dependency updates and maintenance need no new stage artifacts. |
| Self-contained workflow | Checked-in prompts work without an external skill. Planning no longer runs the shared context generator. |
| Custody and release policy | Added unsupported-device validation protection and release-PR ownership of CHANGELOG entries. |
| Representative stories | Scoped seeded population requirements to new or changed populations. |
| Constitution governance | Version 2.0.0 explicitly replaces master's 1.0.0 and preserves existing native plans' reviewed gate formats. |
| Migration evidence | Added a portable current summary and retained old bases, counts, host paths and publication statements as historical evidence. |
| Assistant entrypoints | Repaired .opencode and moved the command index outside commands/, leaving exactly nine stage prompts. |
| Development guidance | Identified default as mainnet, documented preprod development and corrected the Nix source paths. |

Validation through the project Nix environment:

- `node tests/docs-check.js`: passed over 106 active documents.
- `bash tests/speckit-helpers.sh`: passed isolated collision, ordinary-branch,
  override, invalid-input, non-Git and plan-initialization fixtures.
- `nix build .#checks.x86_64-linux.shellcheck .#checks.x86_64-linux.speckit-helpers --no-link -L`:
  passed; the log names all four helpers as checked and reports zero failed files.
- `treefmt`: passed with zero changes; final check recorded below.
- Preservation audit: all 484 source hashes and destinations verified, all
  23 byte-preserved files and 71 protected sections match master. Both assistant
  links resolve to .specify; the command directory contains exactly nine prompts.

The first Nix fixture run exposed an unpatched test-copy shebang and an intentional
literal shell-substitution input flagged by ShellCheck. The harness now patches
its sandbox copies and documents that one literal test input; all helper lint
coverage remains enabled. A one-off preservation probe initially mistook a
heading inside a fenced example for a document boundary. Correcting its Markdown
section parsing verified all recorded hashes without changing any historical
content or expected hashes.

No application, translation catalog, dependency or release artifact changed in
this follow-up. Historical compile/Jest results were not rerun as review evidence.
The development shell rebuilt native modules successfully and still emitted its
Electron binary symlink warning. No GUI or installed-artifact claim follows.

Final review checks: `treefmt --fail-on-change`, active documentation, helper
fixtures and `git diff --check` all passed after the review edits. The PR
description was updated with the rebased source, current counts, self-contained
workflow and dated verification, and read back for verification. No review
replies or issue submissions were posted; implementation changes remain local
and uncommitted.

## Approval follow-up — 2026-12-15

Publication correction to the preceding entry: the earlier review changes were
committed and pushed; the approved PR head and local HEAD were `a07c4fc1c`, with
migration commit `9ed407d8c`. The earlier statement that those changes remained
uncommitted records their state before that publication, not their current state.

Approval review 6344106710 ratified constitution 2.0.0 on 2026-12-15. Its required
status correction and all eight additional comments are addressed: session-user
authority is defined consistently; repository guidance remains actionable without
granting external authorization; fallback protection covers transaction
construction; changelog ownership and gate wording agree across active guidance;
the spec records descriptive feature names and self-contained prompts.

Plan initialization now refuses a missing implicitly selected directory before
creating it or writing a plan. Fixtures check that master leaves specs/master
absent and that a missing 008-example leaves specs/008-other/plan.md empty.
Explicit SPECIFY_FEATURE creation remains covered. The ineffective assertion
about an unrelated spec.md file was removed.

Validation for the approval follow-up passed:

- `node tests/docs-check.js`: 106 active documents.
- `bash tests/speckit-helpers.sh`: all fixtures, including implicit creation
  refusal and unchanged neighboring plans, passed.
- `nix build .#checks.x86_64-linux.shellcheck .#checks.x86_64-linux.speckit-helpers --no-link -L`:
  both derivations passed; ShellCheck reported zero failed files.
- `treefmt --fail-on-change`: zero changes; `git diff --check` passed.

The current follow-up changes are local; no commit, push, review reply or merge
was performed for this approval follow-up. The earlier publication correction
above refers only to the previously approved head. No runtime application or
translation catalog changed, so application compile/Jest were not rerun.

Commit integration — 2026-12-15: the approval follow-up is folded into the
existing migration and CI-test commits. The local/uncommitted statement above
records the state before this integration. Documentation and the plan-creation
guard belong to the migration commit; regression fixtures belong to the CI-test
commit. The final tree matches the verified follow-up content. No push was
performed as part of this integration.
