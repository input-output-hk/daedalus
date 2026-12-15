# Feature Specification: Spec Kit migration and project constitution

**Branch**: `004-speckit-migration`
**Created**: 2026-12-04
**Status**: Implemented and validated; constitution 2.0.0 ratified on 2026-12-15 by approval of PR #3508
**Input**: Migrate existing agent documentation to Spec Kit in a sibling worktree;
define the project constitution from established agreements, including mandatory
human Japanese translation and `!!!English text` pending translation.

## User scenarios and acceptance

### US1 — Find and continue existing work (P1)

An engineer can find every existing planning workspace, decision, task graph,
research file, asset, operating procedure and domain playbook after migration.

Given the tracked `.agent/` tree on the base commit, when migration completes,
every source file has an explicit destination; existing task IDs, completion
states and chronological log entries are preserved. Links that were valid before
relocation continue to resolve, except historical references explicitly retained
inside immutable logs and resolved through the migration map.

### US2 — Apply the project constitution (P1)

An agent reads one project constitution and applies its invariants during
specification, planning, implementation and review.

Given new or changed English copy without a supplied human translation, when
an agent updates the Japanese catalog, its value is `!!!` followed by the current
English text. The agent never invents Japanese, silently retains a stale Japanese
translation for changed meaning, or removes the marker to claim completion.

Given security, wallet-state, packaging or hardware changes, when work is planned,
the plan identifies the applicable authority, data-safety and evidence gates.

### US3 — Use native Spec Kit stages (P2)

New product features use `specs/<feature-name>/spec.md`, `plan.md`, `tasks.md` and
checklists, with project-specific templates and working Bash prerequisites.
Existing reviewed plans remain usable without pretending their unfinished work
is completed or regenerating their task graphs from generic templates.

## Requirements

- FR-001: Isolate changes in a verified sibling worktree based on `master`.
- FR-002: Inventory and relocate all tracked `.agent/` artifacts; preserve binary
  assets and append-only historical log sections byte for byte.
- FR-003: Put existing planning workspaces in `specs/legacy/`, preserving their
  names and internal structure. This is imported work, not newly numbered work.
- FR-004: Put reusable context in `.specify/` and make AGENTS/CLAUDE route to the
  constitution, index, native workflow and affected domain guidance.
- FR-005: Record the old/new paths and original SHA-256 for every imported file;
  repair navigation without rewriting historical claims or log entries.
- FR-006: Define enforceable principles from explicit instructions, current
  repository evidence and applicable remembered feedback, with source references.
  Keep private memories and personal details out of the public repository.
- FR-007: Correct contradictory i18n guidance and propagate constitution gates
  into spec, plan, task and checklist templates.
- FR-008: Exclude the migrated planning/context trees from application packaging
  and Nix application source, preserving the existing exclusion boundary.
- FR-009: Preserve historical exemptions in the documentation checker and validate
  active instructions, helper paths, links, inventory and relevant source filters.
- FR-010: Record provenance of the portable Spec Kit snapshot; do not import
  sibling feature-specific state or claim slash-command registration.
- FR-011: Supply project-local command prompts for `/speckit.specify`,
  `/speckit.clarify`, `/speckit.plan`, `/speckit.tasks`, `/speckit.analyze`,
  `/speckit.checklist`, `/speckit.implement`, `/speckit.constitution` and
  `/speckit.taskstoissues`. Make them discoverable through `.claude/commands/`
  using the existing symlink, with stage boundaries and constitutional gates.
  Every assistant can read the checked-in prompts directly; no installed skill
  is required. Optional installed skills must respect the project workflow.

## Scope and assumptions

The requested `.agents` refers to the tracked `.agent` directory; no `.agents`
directory exists on the base. Existing `.specify` setups in sibling features are
context, not content to merge. Project architecture documentation remains the
detailed design authority; the constitution records durable boundaries rather
than freezing dependency versions, experimental decisions or release matrices.

Application behavior, dependency versions, production activation and external
publication are outside scope. Number `003` was concurrently allocated to
`003-daedalus-architecture`; this migration uses `004` and never reuses `003`.

## Review scope clarification — 2026-12-15

US3 and FR-011 now describe the self-contained workflow agreed during PR #3508
review: complete descriptive feature names replace numeric identity, and the
checked-in prompts work without an external skill. Existing numbered directories
remain valid complete names. Fixes, dependency updates and maintenance need no
new stage artifacts. This clarifies the reviewed implementation; no existing
task graph or historical feature evidence is replaced. The constitution's
ratification is recorded by approval review 6344106710 on 2026-12-15.

## Edge cases

- Historical links and dates must not become claims of current implementation.
- Append-only logs may contain old rooted paths; retain bytes and supply a map.
- Existing broken links must be distinguished from migration regressions.
- Native helpers must resolve this worktree, never a sibling feature with a
  similar number; legacy work uses explicit source documents until adopted.
- Catalog synchronization does not establish translation quality or completion.
- Ignore rules must cover JSON, scripts and images as well as Markdown.

## Success criteria

1. Every tracked source artifact is accounted for exactly once in the map.
2. Binary assets and protected log sections retain their original bytes.
3. There are no newly broken local Markdown links outside protected history.
4. Native prerequisite checks resolve `specs/004-speckit-migration` here.
5. The constitution and all active workflow/template instructions agree on
   Japanese translation ownership, evidence and Spec Kit stage requirements.
6. Required relevant checks pass, with limitations recorded explicitly.
