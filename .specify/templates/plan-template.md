# Implementation Plan: [FEATURE]

**Branch**: `[branch]` | **Feature directory**: `[feature-name]` | **Date**: [DATE] | **Spec**: [spec.md](spec.md)

## Summary and existing decisions

[Technical approach, actual source paths, reviewed precedents, assumptions and
explicit deviations. Read source and preserve locked decisions.]

## Technical Context

**Language/Version**: [Actual project stack from source]
**Primary Dependencies**: [Pinned affected dependencies; no speculative upgrades]
**Storage**: [Wallet/node/profile state and ownership, or not applicable]
**Testing**: [Affected Jest/TypeScript, Rust, Cucumber, UI/platform checks]
**Target Platform**: [Supported affected platforms and limitations]
**Project Type**: [Affected application/tooling domain]
**Constraints**: [Performance, security, recovery, rollout]

## Constitution Check

Before research/design AND after design, mark each row pass, not applicable with
reason, or exception requiring an explicit decision. Link evidence/requirements.
An exception stays visible in tasks until resolved; templates cannot waive it.

| Gate | Before design | After design | Evidence / reason |
|---|---|---|---|
| I: Scope, existing decisions, stages, task dependencies | [status] | [status] | [reference] |
| II: English copy, human Japanese translation, `!!!` and ICU placeholders | [status] | [status] | [reference] |
| III–IV: Custody, consent, secrets, exact IPC/remote-content authority, mTLS | [status] | [status] | [reference] |
| V: Wallet/network/profile data safety, cancellation, process ownership, recovery | [status] | [status] | [reference] |
| VI, IX: Reproducible pins, tooling and dependency/packaging compatibility, provenance | [status] | [status] | [reference] |
| VII–VIII: Automated, UI, physical/platform and installed-artifact evidence | [status] | [status] | [reference] |
| X–XI: Scoped work, external-action scope, history and disclosure | [status] | [status] | [reference] |

## Affected structure and contracts

[Actual source/main, source/renderer, source/common, watchdog, tests, Storybook,
perSystem/flake/installers/release-cli paths as relevant. Describe typed IPC/API
contracts, sender/frame authority, data formats and process lifecycle.]

## UI, copy and translation

[State model, theme tokens, accessible behavior, realistic seeded Storybook data,
production selectors, English messages and human translator handoff. Agents MUST
leave new/changed Japanese as `!!!English text` pending a human translation.
Update changed English catalog values explicitly. Governance catalog keys need
final English and human Japanese before required Jest checks pass; plan the
translator handoff as a blocking dependency.]

## Migration, rollout and rollback

[Identity/data preservation, supported artifacts, failure and cancellation
recovery, production gates, operator/manual steps, rollback and residual risks.
Do not infer database compatibility from API compatibility or authorize release.]

## Validation and evidence

[Reproducible commands, affected boundary tests and evidence needed for acceptance.
Minimum JS/TS: compile + Jest + lint, i18n:manage for message changes; Rust:
formatting + cargo test + Clippy; affected stylelint, Cucumber and Storybook checks.
Hydra required remains the CI gate. Relevant required + nonrequired Hydra results
can supply build evidence. Physical/platform claims require actual evidence.
Report failed checks and unresolved acceptance; do not weaken gates.]

## Supporting artifacts and task handoff

[Create research.md, contracts/, data-model.md or quickstart.md only where useful.
Map imported task IDs/states and unresolved gates if adopting legacy work.
Identify the execution owner; do not leave competing task graphs.]
