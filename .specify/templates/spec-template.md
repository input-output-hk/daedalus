# Feature Specification: [FEATURE]

**Branch**: `[branch]` | **Feature directory**: `[feature-name]` | **Created**: [DATE] | **Status**: Draft
**Input**: [Actual user request]

Read `.specify/memory/constitution.md` and relevant existing plans first. Use the
checked-in stage prompts. Do not create a second spec for already specified work.

## Problem, outcomes and scope

[Who needs what, why, measurable outcomes, in scope, non-goals and assumptions.]

## Existing decisions and sources

[Link actual code, reviewed plans/contracts and imported tasks. Identify any
explicit handoff from legacy tracking; do not recreate completed stages.]

## Prioritized user scenarios and acceptance

### US1 — [Outcome] (P1)

[User journey and why it matters.]

**Independent verification**: [Observable user outcome and relevant boundary.]

1. Given [state], when [action], then [testable result].
2. Given [failure/rejection/interruption], when [action], then [safe recovery].

[Repeat for independently testable stories as needed.]

## Requirements

- FR-001: [Testable user or system requirement linked to a story.]
- NFR-001: [Measurable security, privacy, reliability, accessibility or performance requirement.]

## Edge cases and constraints

[As applicable: wallet/network/profile identity, data safety, offline/partial
state, cancellation/retry, process cleanup, hardware rejection/disconnection,
IPC authority, supported platforms, themes, long/non-Latin names and large data.]

## Copy and translation ownership

[New/changed message IDs, English meaning and translator context. Japanese MUST
be translated by a human translator; agents leave `!!!English text` until human
copy is supplied, and reset stale Japanese after English meaning changes.
Preserve ICU placeholders and track translation separately from catalog checks.
If no copy is affected, explain why this is not applicable.]

## Success criteria and evidence

[Measurable results mapped to requirements. State what requires automated,
integration, physical-device, UI or installed-artifact evidence. Distinguish
mocks, assumptions and live results; do not invent verification.]

## Open decisions

[Material unresolved decisions only. Design/implementation choices belong in the
plan. Do not weaken constitutional gates to eliminate an open question.]
