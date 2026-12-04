# Daedalus specifications and planning history

New features use `specs/<number>-<name>/spec.md`, `plan.md`, `tasks.md`, and
`checklists/requirements.md`. Read the [constitution](../.specify/memory/constitution.md)
and [native workflow](../.specify/workflows/speckit.md) before allocating a feature.
Existing numbers in all worktrees/branches and known abandoned specs count toward
max+1; absence from this branch does not make a number available.

## Native work on this branch

| Feature | State |
|---|---|
| [004 Spec Kit migration](004-speckit-migration/spec.md) | Constitution and migration; see its tasks and validation for actual progress |

Related sibling features `001-macos-local-release`, `002-quetzal-wallet` and
`003-daedalus-architecture` are not imported here. Number `003` was concurrently
allocated while this worktree was created; the migration moved to `004`.

## Imported workspaces

All existing planning artifacts are under `legacy/`, retaining their names,
assets, task graphs and status evidence. The table is navigation, not a claim of
implementation or release readiness. Read the actual feature documents and final
log entries; [the original index](legacy/readme.md) contains historical guidance
and status summaries which can lag implementation.

| Domain | Imported workspace |
|---|---|
| Chain repair | [Repair](legacy/chain-db-repair/), [targeted repair](legacy/chain-db-targeted-repair/) |
| dApps / CIP-30 | [Threat model, plans and release gates](legacy/dapp-browser-cip30/) |
| Dependencies | [Hygiene](legacy/dependency-hygiene/), [Node.js updates](legacy/nodejs-deps-update/) |
| Governance | [DRep discovery and UI](legacy/governance/) |
| Hardware wallets | [Ledger Flex](legacy/ledger-flex-support/spec.md) |
| Linux | [Repackaging](legacy/linux-repackaging/), [repository publishing](legacy/linux-repo-publishing/) |
| Mithril | [Bootstrap/UX](legacy/mithril/), [partial sync](legacy/mithril-partial-sync/), [watchdog integration](legacy/mithril-watchdog/) |
| Installer profiles | [Shared test environments](legacy/shared-test-environment-packaging/spec.md) |
| Backend supervision | [Watchdog](legacy/watchdog/) |

## Preservation and adoption

The [migration map](../.specify/migration-map.json) lists every original tracked
file, destination and original SHA-256. Task IDs, statuses, binary assets and
append-only history are preserved. Rooted paths inside protected history and
shipped changelog entries remain as originally written; replace `.agent/plans/`
with `specs/legacy/` and other `.agent/` prefixes with `.specify/` to locate them.
Some links were already absent on the base commit; this migration does not invent
their missing evidence.

Do not follow the archived README's old requirement to create new JSON task
graphs in `.agent/plans/`. Use local native templates. Continuing an imported
feature reuses its reviewed plan; adopting it into a numbered spec requires an
explicit source/task mapping and execution-owner handoff. Never duplicate a
tracker, erase unresolved gates or mark an imported task complete by migration.
