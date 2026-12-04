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
3. For genuinely new numbered work, run `git worktree list` and `git branch -a`;
   inspect existing specs across accessible worktrees and known abandoned numbers.
   Allocate max+1, never an abandoned number. Create a sibling worktree based on
   the explicitly selected base, following the established layout. Immediately
   run `git worktree list` and verify its absolute host path before writing there.
   Do not switch the user's current worktree or use a branch-switching generator.
4. In the selected worktree, use `.specify/templates/spec-template.md` to write
   `specs/<number>-<name>/spec.md`: problem, prioritized user journeys,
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
markers do not authorize agents. If an approach/check fails, explain and ask
before implementing a different approach.
