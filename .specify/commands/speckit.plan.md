---
description: Produce a constitution-checked Daedalus implementation plan.
argument-hint: Optional technical constraints or planning focus
---

## User input

$ARGUMENTS

## Instructions

1. Read `AGENTS.md`, `.specify/memory/constitution.md` and
   `.specify/workflows/speckit.md`. Resolve paths using
   `.specify/scripts/bash/check-prerequisites.sh --json --paths-only` and verify
   the selected branch/worktree/spec. Read the actual specification and sources.
2. Preserve reviewed decisions and completed stages. If `plan.md` is missing,
   `.specify/scripts/bash/setup-plan.sh --json` initializes it. Never run that
   helper over an existing developed plan: it overwrites the file. Its stdout may
   contain a status line before the JSON record.
3. Use `.specify/templates/plan-template.md`. Capture actual stack/dependencies,
   storage ownership, supported platforms, affected source paths and constraints.
   Inspect current checkout source directly; use the agentic-nix workflow for
   external source. Research genuine unknowns, labeling assumptions and evidence.
4. Assess every constitution gate before design and again afterward: stage/scope
   and prior decisions; human Japanese translation with `!!!English text`; custody,
   consent, exact IPC/remote authority and mTLS; wallet-state/process recovery;
   Nix/pins/packaging/provenance; realistic UI and actual boundary evidence;
   worktree/external-action/history/disclosure constraints. Mark pass, not
   applicable with reason, or explicit unresolved exception. Never waive a gate.
5. Design typed contracts, process/data ownership, failure/cancellation/retry,
   UI/themes/accessibility, migration, rollback, rollout and manual evidence as
   applicable. Write `research.md`, `data-model.md`, `contracts/` and `quickstart.md`
   only when useful; keep unfinished hardware/installed-artifact gates visible.
6. If adopting imported work, map original sources, task IDs/statuses and unresolved
   gates. Define one execution owner; do not discard or duplicate a task graph.
7. If agent context needs updating, use
   `.specify/scripts/bash/update-agent-context.sh codex`, inspect its diff and
   preserve manual rules and the short routing index. Never run without an agent
   argument. Do not change other assistants' files incidentally.
8. Report the plan, supporting artifacts, evidence gaps and next stage. Stop at
   planning unless additional stages were explicitly authorized.

Use Nix for tools. No automatic commit, issue creation, signing or publication.
Explain failed approaches/checks and ask before implementing a different approach.
