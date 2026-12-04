---
description: Resolve material ambiguities in the selected Daedalus specification.
argument-hint: Optional feature selector or clarification focus
---

## User input

$ARGUMENTS

## Instructions

1. Read `AGENTS.md`, `.specify/memory/constitution.md` and
   `.specify/workflows/speckit.md`. Resolve the selected worktree/spec with
   `.specify/scripts/bash/check-prerequisites.sh --json --paths-only`.
   Inspect the returned paths; do not silently select another worktree or feature.
2. Read its `spec.md`, existing plan/tasks if present, relevant reviewed sources
   and the local spec/checklist templates. Do not allocate a new feature number.
3. Identify ambiguities that materially affect scope, user outcomes, acceptance,
   security/IPC authority, wallet/network identity, data recovery, compatibility,
   translation ownership or required evidence. Resolve what source already answers.
4. Ask concise, prioritized questions one at a time, normally no more than five.
   Offer concrete alternatives when useful. Never treat elapsed time or an
   unanswered question as approval for dependent work. State routine assumptions.
5. Record each answer under a dated Clarifications section in `spec.md` and update
   its affected requirements, acceptance and edge cases consistently. Preserve
   prior decisions and append-only history. If an answer affects an existing
   plan/task, identify the follow-up instead of pretending it has been implemented.
6. Japanese must be translated by a human translator; leave `!!!English text`
   pending supplied human copy. Do not ask an LLM to resolve Japanese wording.
7. Update the requirements checklist and report what was clarified, what remains
   unresolved and which later artifacts need attention. Stop at clarification.

No automatic implementation, commits or external publication. If an approach or
check fails, explain and ask before implementing a different approach.
