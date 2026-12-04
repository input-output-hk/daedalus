---
description: Create or update a Daedalus feature specification from a user request.
argument-hint: Feature description
---

## User input

$ARGUMENTS

## Instructions

1. Read `AGENTS.md`, `.specify/memory/constitution.md`,
   `.specify/workflows/speckit.md`, and relevant domain guidance. Treat the user
   input above as the actual feature request. Honor a request for this stage only.
2. Look for an existing matching spec or reviewed imported plan in `specs/`.
   Reuse completed stages and decisions; do not create a duplicate feature.
3. For a new product capability or substantial workflow change, choose a
   descriptive complete feature name and inspect `specs/` for matching existing
   work. Numbers are not global identities. Branch naming and worktree layout
   follow the maintainer's configuration. Fixes, dependency updates and
   maintenance need no new spec, plan or tasks. Verify the selected directory
   before writing; preserve unrelated work.
4. In the selected worktree, use `.specify/templates/spec-template.md` to write
   `specs/<feature-name>/spec.md`: problem, prioritized user journeys,
   Given/When/Then acceptance, scope/non-goals, assumptions, edge cases, testable
   requirements and measurable success criteria. Link actual prior sources.
   Keep implementation choices for the plan.
5. For new/changed product copy, specify English meaning, stable IDs, context and
   ICU variables. Japanese requires a human translator: agents retain
   `!!!English text` until human copy is supplied, including when old Japanese
   becomes stale after an English meaning change.
6. Create `checklists/requirements.md` from the local checklist template. Check
   clarity, testability, constitutional coverage and unresolved decisions. Ask
   only material questions that cannot be resolved from available context; record
   assumptions explicitly. Do not invent verification or completion evidence.
7. Report the absolute worktree path, branch, spec, checklist and remaining
   decisions. Stop after specification unless further stages were authorized.

No automatic commits, pushes, external issues or production actions. `[P]`
markers do not authorize agents. Report failed checks and unresolved gates
without weakening them. Follow the maintainer's configured recovery preferences.
