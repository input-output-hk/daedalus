---
description: Keep project documentation and Spec Kit artifacts current
---

# Documentation updates

Read the [index](../readme.md) and [constitution](../memory/constitution.md).
Update focused existing guidance when behavior changes, and link new documents
from the relevant index. Avoid copying rules into multiple entrypoints.

| Change | Destination |
|---|---|
| New feature | `specs/<feature-name>/spec.md`, `plan.md`, `tasks.md` and supporting evidence; fixes, dependency updates and maintenance need no new stage artifacts |
| Architecture / IPC / backend | `.specify/system/architecture.md`, `api-endpoints.md`, `watchdog.md` as relevant |
| Store responsibilities | `.specify/system/state-management.md` |
| Working procedure | `.specify/workflows/<domain>.md` |
| Reusable domain playbook | `.specify/skills/<domain>/SKILL.md` |
| Resolved issue | `.specify/SOPs/<domain>/` and its index |
| Release recovery | `.specify/ops/` |
| Out-of-scope non-sensitive issue | `.specify/findings/` and its index |
| Changed invariant | `.specify/memory/constitution.md`, version/amendment record, affected templates/playbooks |

The [Spec Kit workflow](speckit.md) replaces the former requirement to create a
new PRD and tasks JSON in `.agent/plans/`. Imported task graphs in `specs/legacy/`
remain usable and must not be discarded merely to normalize format. Follow the
explicit handoff procedure when adopting one into native tasks.

Keep active status and tasks synchronized with actual work. Historical status,
progress, execution and review logs are append-only: read the last entry and
append dated evidence or corrections at the end, preserving chronological order.
Do not reorder earlier entries or normalize signed/hash-sensitive evidence.

This is a public repository. Do not write unfixed shipped exploit surfaces or
revealing pointers here. Raise them privately through the established process.
Japanese copy requires a human translator; retain `!!!English text` until then.

Run `node tests/docs-check.js` for active navigation, commands and
source-version consistency. Check actual changed links and artifact paths;
imported history is exempt from present-tense assertions. Use appropriate
formatting and affected source checks, and state any unverified commands or
platform evidence. A documentation update does not authorize a commit or push.
