# Migration validation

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
