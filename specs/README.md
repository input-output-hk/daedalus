# Daedalus specifications and planning history

New product features use `specs/<feature-name>/spec.md`, `plan.md`, `tasks.md`, and
`checklists/requirements.md`. Read the [constitution](../.specify/memory/constitution.md)
and [workflow](../.specify/workflows/speckit.md) before creating a feature.
Fixes, dependency updates and maintenance need no new stage artifacts. Match
complete directory names; existing numeric prefixes are historical labels and
do not require global allocation. Maintainers set naming/worktree conventions
in their own configuration.

## Native work on this branch

| Feature | State |
|---|---|
| [001 macOS local release](001-macos-local-release/spec.md) | Imported from master; see tasks and native acceptance evidence |
| [004 Spec Kit migration](004-speckit-migration/spec.md) | Constitution and migration; see its tasks and validation for actual progress |
| [005 Windows local signing](005-windows-local-signing/spec.md) | Imported from master; see tasks for signing and platform evidence |
| [006 Direct Nix signing](006-direct-nix-signing/spec.md) | Imported from master; see tasks for acquisition and signing evidence |
| [007 Native Trezor USB](007-trezor-native-usb/spec.md) | Direct USB and recovery guidance; see [validation](007-trezor-native-usb/validation.md) for pending physical acceptance |
| [008 Parallel release signing](008-parallel-release-signing/spec.md) | Concurrent workers and GPG checkpoint; see tasks for checks and pending live acceptance |

Related sibling features `002-quetzal-wallet` and `003-daedalus-architecture`
are not imported here. Number `003` was concurrently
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
| Hardware wallets | [Ledger Flex](legacy/ledger-flex-support/spec.md), [repair](legacy/hardware-wallet-repair/spec.md) |
| Linux | [Repackaging](legacy/linux-repackaging/), [repository publishing](legacy/linux-repo-publishing/) |
| Mithril | [Bootstrap/UX](legacy/mithril/), [partial sync](legacy/mithril-partial-sync/), [watchdog integration](legacy/mithril-watchdog/), [converter ledger replay](legacy/mithril-converter-ledger-replay/spec.md) |
| Release signing | [macOS](legacy/macos-local-release/README.md), [Windows](legacy/windows-local-signing/README.md), [direct Nix signing](legacy/direct-nix-signing/README.md) |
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
feature reuses its reviewed plan; adopting it into a native spec requires an
explicit source/task mapping and execution-owner handoff. Never duplicate a
tracker, erase unresolved gates or mark an imported task complete by migration.
