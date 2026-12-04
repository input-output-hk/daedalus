# Tasks: [FEATURE]

**Input**: [spec.md](spec.md), [plan.md](plan.md), applicable contracts/research.
**Prerequisites**: Completed selected stages; unresolved constitution exceptions
must be explicit. Reuse existing task graphs and map legacy IDs on adoption.

Tasks use `- [ ] T001 [US1] Action in exact/path` and explicit dependencies.
`[P]` means independent work is possible; it does not authorize spawning agents.
Group tasks by user outcome; keep acceptance and evidence attached to each group.
Do not mark a task complete merely because its scaffold or mock exists.

## Foundation

- [ ] T001 Inspect actual source and reviewed contracts at [paths]; resolve gates.
- [ ] T002 Define affected shared contracts/data/process ownership at [paths].

## US1 — [Outcome]

- [ ] T003 [US1] Implement [behavior] in [path]; depends on [task IDs].
- [ ] T004 [US1] Verify [observable outcome, failure/cancel/recovery boundaries]
  with [appropriate tests/evidence]; depends on [task IDs].

## Copy and human translation [or explain not applicable]

- [ ] T005 [US1] Add English messages, stable IDs, context and ICU placeholders.
- [ ] T006 [US1] Synchronize catalogs; set new/changed Japanese to `!!!English text`
  until a human translator supplies copy. Do not retain stale Japanese meaning.
- [ ] T007 [US1] Obtain human translation [owner/evidence]; insert supplied text
  verbatim and mechanically verify placeholders. Keep pending if unavailable.

## Validation and handoff

- [ ] T008 Run applicable checks in Nix: JS/TS compile + Jest, Rust-only treefmt +
  Clippy, affected integration/UI/platform checks. Record exact results and limits.
- [ ] T009 Verify realistic seeded UI states, themes and accessibility if affected.
- [ ] T010 Verify data preservation, rollback, package identity and release gates
  if affected; mocks are insufficient for physical/platform acceptance.
- [ ] T011 Update focused documentation, task state and dated append-only history.
- [ ] T012 Review requirements, constitutional gates, pending translation and
  manual evidence. No automatic commit, push or publication follows completion.

Tests required by the constitution/project are mandatory; do not inherit a generic
“tests optional” rule. Avoid tests that merely mirror low-impact implementation.
Explain failed approaches/checks and ask before implementing a different approach.
Replace sample tasks with actual dependency-aware tasks; remove inapplicable ones
with a reason, preserving unresolved acceptance work.
