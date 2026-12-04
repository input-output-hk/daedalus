---
description: Review Spec Kit artifacts for consistency, coverage and constitutional compliance.
argument-hint: Optional analysis focus
---

## User input

$ARGUMENTS

## Instructions

1. This is a read-only analysis. Read `AGENTS.md`,
   `.specify/memory/constitution.md` and `.specify/workflows/speckit.md`.
2. Run `.specify/scripts/bash/check-prerequisites.sh --json --require-tasks --include-tasks`.
   Verify the selected feature/worktree, then read its spec, plan, tasks,
   checklists, supporting contracts/research and relevant reviewed source.
3. Build a requirements-to-stories-to-tasks coverage map. Identify contradictions,
   duplicate or missing requirements, untestable acceptance, undocumented scope
   changes, broken dependencies, lost legacy tasks and status/evidence mismatches.
4. Check every constitution gate, including human Japanese translation ownership
   and `!!!English text`, stale-copy handling, custody/consent, IPC/remote authority,
   mTLS, wallet/network state, process cancellation/recovery, reproducible pins,
   tooling and dependency/packaging compatibility, realistic
   seeded UI data, packaging/provenance and actual boundary evidence.
5. Treat an unresolved constitutional violation as critical. Distinguish missing
   implementation evidence from missing requirements, and mocks from live/device/
   installed-artifact tests. Do not flag redundant local builds when relevant
   required and nonrequired Hydra evidence already establishes the same revision.
6. Report a concise findings table: ID, severity, source path/section, concrete
   inconsistency, user impact and recommended correction. Include uncovered
   requirements, blocking decisions and practical next steps. State unknowns.
7. Do not edit artifacts, mark tasks complete, implement fixes or publish findings.
   Keep unfixed exploit surfaces in shipped code private under the disclosure
   policy; do not create a revealing public repository report.

External actions require authorization from the session user. Report failed
checks and unresolved gates without weakening them.
