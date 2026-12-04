---
description: Turn an explicitly authorized Daedalus task selection into GitHub issues.
argument-hint: Target repository and tasks to publish, or request a local mapping
---

## User input

$ARGUMENTS

## Instructions

1. Read `AGENTS.md`, `.specify/memory/constitution.md` and
   `.specify/workflows/speckit.md`. Run
   `.specify/scripts/bash/check-prerequisites.sh --json --require-tasks --include-tasks`.
   Verify the selected feature/worktree and read its spec, plan and actual tasks.
2. Inspect the current Git remote/repository identity and the user's intended
   target. Do not guess the destination from a historical URL or publish to a
   fork accidentally. Reuse existing issues when task mapping already exists.
3. Prepare a concrete task-to-issue mapping: task IDs, title, user-facing problem
   and outcome, scope, dependencies, acceptance, validation and source references.
   Preserve task state and unresolved translation/platform/security gates. Japanese
   requires a human translator; leave `!!!English text` until human copy exists.
4. Issue creation is external publication. Confirm the user's actual request
   explicitly authorizes creating issues in the verified target for the selected
   tasks. Invocation with no clear target/scope/creation authorization is not a
   blanket publication grant: prepare the local mapping first and request the
   missing decision. If authorization is already clear, do not ask again.
5. Review disclosure: this repository is public. Never create a public issue or
   revealing pointer describing an unfixed exploit surface in shipped code; use
   the established private process. Do not include secrets or private archives.
6. Once explicitly authorized, create only the mapped issues using connected
   GitHub tools or `gh`, preserving exact bodies and newlines. Record returned
   issue URLs and task-ID mapping in the selected workspace; update dependency
   references after actual issue creation. Never invent successful submissions.
7. Report created/reused issues, remaining tasks and actual failures. Creating
   issues does not authorize implementation, assignment notifications, commits,
   review submission or release actions. If publication was not authorized, stop
   at the concrete local mapping rather than writing externally.

Explain failed approaches/checks and ask before implementing a different approach.
