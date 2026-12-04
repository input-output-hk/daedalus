---
description: Create a focused checklist for the quality of Daedalus requirements.
argument-hint: Checklist domain, purpose or focus
---

## User input

$ARGUMENTS

## Instructions

1. Read `AGENTS.md`, `.specify/memory/constitution.md` and
   `.specify/workflows/speckit.md`. Resolve the selected feature with
   `.specify/scripts/bash/check-prerequisites.sh --json --paths-only` and inspect
   its actual spec, plan/tasks if available, existing checklists and sources.
2. Determine the requested domain and intended reviewer. Ask only a material
   missing scope question; otherwise state a reasonable scoped assumption.
3. Use `.specify/templates/checklist-template.md` to create or update the relevant
   `checklists/<domain>.md`, using unique item IDs and references to requirements
   or plan decisions. Preserve existing reviewed results and historical evidence.
4. Test requirement completeness, clarity, consistency, measurability, scenario/
   edge-case coverage, dependencies, assumptions and traceability. A checklist
   assesses whether requirements are good enough to implement and verify; it is
   not proof that the application passed tests.
5. Include applicable constitutional questions: human Japanese translator and
   `!!!English text` ownership; exact security/consent/IPC boundaries; state and
   recovery safety; Nix/platform/release provenance; representative UI data and
   actual physical/installed-artifact evidence. Explain inapplicable domains.
6. Do not check items solely because generic template text exists. Record unresolved
   questions, missing acceptance and exceptions. Report the checklist path, scope
   and remaining requirement gaps. Stop at the requested checklist work.

Do not generate Japanese, change product code, publish findings or commit
implicitly. If an approach/check fails, explain and ask before a different approach.
